is_xml_missing <- function(node) {
  inherits(node, "xml_missing")
}

soap_envelope_ns <- function(soap_version = "1.1") {
  if (identical(soap_version, "1.2")) {
    "http://www.w3.org/2003/05/soap-envelope"
  } else {
    "http://schemas.xmlsoap.org/soap/envelope/"
  }
}

soap_content_type <- function(action = "", soap_version = "1.1") {
  if (identical(soap_version, "1.2")) {
    if (!is.null(action) && length(action) == 1L && !is.na(action) && nzchar(action)) {
      sprintf('application/soap+xml; charset=utf-8; action="%s"', action)
    } else {
      "application/soap+xml; charset=utf-8"
    }
  } else {
    "text/xml; charset=utf-8"
  }
}

soap_get_active_default_ns <- function(node) {
  cur <- node
  while (inherits(cur, "xml_node") && xml2::xml_type(cur) == "element") {
    ns_attr <- xml2::xml_attr(cur, "xmlns")
    if (!is.na(ns_attr)) {
      return(ns_attr)
    }
    cur <- xml2::xml_parent(cur)
  }
  ""
}

soap_add_namespaced_child <- function(parent, name, node_ns, text = NULL) {
  parent_ns <- soap_get_active_default_ns(parent)
  needs_xmlns <- !is.null(node_ns) && length(node_ns) == 1L && !is.na(node_ns) && !identical(node_ns, parent_ns)

  if (is.null(text)) {
    if (needs_xmlns && nzchar(node_ns)) {
      return(xml2::xml_add_child(parent, name, xmlns = node_ns))
    }
    node <- xml2::xml_add_child(parent, name)
  } else {
    if (needs_xmlns && nzchar(node_ns)) {
      return(xml2::xml_add_child(parent, name, text, xmlns = node_ns))
    }
    node <- xml2::xml_add_child(parent, name, text)
  }

  if (needs_xmlns && identical(node_ns, "")) {
    xml2::xml_attr(node, "xmlns") <- ""
  }
  node
}

soap_apply_soap_attrs <- function(
  node,
  value,
  attribute_form_default = "unqualified",
  target_namespace_prefix = "tns"
) {
  soap_attrs <- attr(value, "soap_attrs")
  if (is.null(soap_attrs)) {
    return(invisible(NULL))
  }
  for (attr_name in soap_attrs) {
    attr_val <- value[[attr_name]]
    if (!is.null(attr_val) && length(attr_val) > 0L && !is.null(attr_val[[1]]) && !is.na(attr_val[[1]])) {
      attr_str <- if (is.logical(attr_val)) tolower(as.character(attr_val)) else as.character(attr_val)
      full_attr_name <- if (identical(attribute_form_default, "qualified")) {
        paste0(target_namespace_prefix, ":", attr_name)
      } else {
        attr_name
      }
      xml2::xml_attr(node, full_attr_name) <- attr_str
    }
  }
  invisible(NULL)
}

soap_resolve_node_ns <- function(ns = NULL, element_form_default = "unqualified", target_namespace = NULL) {
  if (!is.null(ns)) {
    if (length(ns) == 1L && is.na(ns)) {
      return(NULL)
    }
    return(ns)
  }
  if (identical(element_form_default, "qualified")) {
    if (
      !is.null(target_namespace) &&
        length(target_namespace) == 1L &&
        !is.na(target_namespace) &&
        nzchar(target_namespace)
    ) {
      return(target_namespace)
    }
    return(NULL)
  }
  ""
}

soap_build_xml_node <- function(
  parent,
  name,
  value,
  ns = NULL,
  element_form_default = "unqualified",
  attribute_form_default = "unqualified",
  target_namespace = NULL,
  target_namespace_prefix = "tns"
) {
  if (is.null(value) || (is.atomic(value) && length(value) == 1L && is.na(value))) {
    return(invisible(NULL))
  }

  # Unnamed lists represent repeated elements (maxOccurs="unbounded")
  if (
    is.list(value) &&
      !inherits(value, "soap_object") &&
      (is.null(names(value)) || all(names(value) == ""))
  ) {
    for (item in value) {
      soap_build_xml_node(
        parent,
        name,
        item,
        ns = ns,
        element_form_default = element_form_default,
        attribute_form_default = attribute_form_default,
        target_namespace = target_namespace,
        target_namespace_prefix = target_namespace_prefix
      )
    }
    return(invisible(NULL))
  }

  node_ns <- soap_resolve_node_ns(
    ns = ns,
    element_form_default = element_form_default,
    target_namespace = target_namespace
  )

  if (is.list(value)) {
    simple_field <- attr(value, "soap_simple_content")
    if (!is.null(simple_field) && length(simple_field) == 1L && !is.na(simple_field)) {
      text_val <- value[[simple_field]]
      text_str <- if (
        !is.null(text_val) &&
          length(text_val) > 0L &&
          !(is.atomic(text_val) && length(text_val) == 1L && is.na(text_val))
      ) {
        if (is.logical(text_val)) tolower(as.character(text_val)) else as.character(text_val)
      } else {
        NULL
      }
      child <- soap_add_namespaced_child(parent, name, node_ns, text = text_str)
      soap_apply_soap_attrs(child, value, attribute_form_default, target_namespace_prefix)
      return(invisible(NULL))
    }

    child <- soap_add_namespaced_child(parent, name, node_ns)
    soap_apply_soap_attrs(child, value, attribute_form_default, target_namespace_prefix)
    soap_attrs <- attr(value, "soap_attrs")

    for (key in names(value)) {
      if (!key %in% soap_attrs) {
        soap_build_xml_node(
          child,
          key,
          value[[key]],
          ns = NULL,
          element_form_default = element_form_default,
          attribute_form_default = attribute_form_default,
          target_namespace = target_namespace,
          target_namespace_prefix = target_namespace_prefix
        )
      }
    }
  } else {
    val_str <- if (is.logical(value)) tolower(as.character(value)) else as.character(value)
    soap_add_namespaced_child(parent, name, node_ns, text = val_str)
  }
  invisible(NULL)
}

soap_get_header_ci <- function(headers, target_name) {
  if (is.null(headers) || length(headers) == 0L) {
    return(NULL)
  }
  hdr_names <- names(headers)
  if (is.null(hdr_names)) {
    return(NULL)
  }
  idx <- which(tolower(hdr_names) == tolower(target_name))
  if (length(idx) == 0L) {
    return(NULL)
  }
  headers[[idx[1]]]
}

soap_deserialize_response <- function(response) {
  content_type <- soap_get_header_ci(httr::headers(response), "Content-Type")
  if (
    !is.null(content_type) &&
      length(content_type) > 0L &&
      !is.na(content_type[[1]]) &&
      nzchar(trimws(content_type[[1]])) &&
      !grepl("xml", content_type[[1]], ignore.case = TRUE)
  ) {
    stop("Response is not XML")
  }

  body_text <- httr::content(response, "text", encoding = "UTF-8")
  if (is.null(body_text) || length(body_text) == 0L || is.na(body_text[[1]]) || !nzchar(trimws(body_text[[1]]))) {
    return(NULL)
  }

  xml2::read_xml(body_text[[1]])
}

soap_fault_condition <- function(
  code = NA_character_,
  reason = NA_character_,
  detail = NULL,
  subcode = NULL,
  soap_version = NA_character_,
  call = NULL
) {
  msg <- sprintf("SOAP Fault: [%s] %s", code, reason)
  if (!is.null(detail) && length(detail) == 1L && !is.na(detail) && nzchar(detail)) {
    msg <- paste0(msg, "\nDetail: ", detail)
  }
  structure(
    list(
      message = msg,
      call = call,
      code = code,
      subcode = subcode,
      reason = reason,
      detail = detail,
      soap_version = soap_version
    ),
    class = c("soap_fault", "error", "condition")
  )
}

soap_parse_fault <- function(fault_node, ns = NULL) {
  code_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Code']")
  reason_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Reason']")
  detail_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Detail']")

  code_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='faultcode']")
  reason_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='faultstring']")
  detail_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='detail']")

  ns_uris <- if (!is.null(ns)) unname(as.character(ns)) else character(0)
  is_12_struct <- !is_xml_missing(code_node_12) ||
    !is_xml_missing(reason_node_12) ||
    !is_xml_missing(detail_node_12)
  is_11_struct <- !is_xml_missing(code_node_11) ||
    !is_xml_missing(reason_node_11) ||
    !is_xml_missing(detail_node_11)

  soap_version <- if (is_12_struct) {
    "1.2"
  } else if (is_11_struct) {
    "1.1"
  } else if ("http://www.w3.org/2003/05/soap-envelope" %in% ns_uris) {
    "1.2"
  } else if ("http://schemas.xmlsoap.org/soap/envelope/" %in% ns_uris) {
    "1.1"
  } else {
    NA_character_
  }

  subcode <- NULL
  if (!is_xml_missing(code_node_12)) {
    val_node <- xml2::xml_find_first(code_node_12, "./*[local-name()='Value']")
    code <- if (!is_xml_missing(val_node)) {
      trimws(xml2::xml_text(val_node))
    } else {
      trimws(xml2::xml_text(code_node_12))
    }
    subcode_node <- xml2::xml_find_first(code_node_12, "./*[local-name()='Subcode']")
    if (!is_xml_missing(subcode_node)) {
      sub_val_node <- xml2::xml_find_first(subcode_node, "./*[local-name()='Value']")
      sub_txt <- if (!is_xml_missing(sub_val_node)) {
        trimws(xml2::xml_text(sub_val_node))
      } else {
        trimws(xml2::xml_text(subcode_node))
      }
      if (!is.na(sub_txt) && nzchar(sub_txt)) {
        subcode <- sub_txt
      }
    }
  } else if (!is_xml_missing(code_node_11)) {
    code <- trimws(xml2::xml_text(code_node_11))
  } else {
    code <- NA_character_
  }

  if (!is_xml_missing(reason_node_12)) {
    text_nodes <- xml2::xml_find_all(reason_node_12, "./*[local-name()='Text']")
    if (length(text_nodes) > 0L) {
      langs <- xml2::xml_attr(text_nodes, "lang")
      en_idx <- which(!is.na(langs) & grepl("^en($|-)", langs, ignore.case = TRUE))
      chosen <- if (length(en_idx) > 0L) text_nodes[[en_idx[1]]] else text_nodes[[1]]
      reason <- trimws(xml2::xml_text(chosen))
    } else {
      reason <- trimws(xml2::xml_text(reason_node_12))
    }
  } else if (!is_xml_missing(reason_node_11)) {
    reason <- trimws(xml2::xml_text(reason_node_11))
  } else {
    reason <- NA_character_
  }

  detail_node <- if (!is_xml_missing(detail_node_11)) detail_node_11 else detail_node_12
  detail <- NULL
  if (!is_xml_missing(detail_node)) {
    detail_txt <- trimws(xml2::xml_text(detail_node))
    if (!is.na(detail_txt) && nzchar(detail_txt)) {
      detail <- detail_txt
    }
  }

  list(
    code = code,
    subcode = subcode,
    reason = reason,
    detail = detail,
    soap_version = soap_version
  )
}

soap_handle_fault <- function(response, deserialize_fn = soap_deserialize_response) {
  doc <- tryCatch(
    deserialize_fn(response),
    error = function(e) NULL
  )

  if (is.null(doc)) {
    httr::stop_for_status(response)
    return(invisible(NULL))
  }

  ns <- xml2::xml_ns(doc)

  fault_node <- tryCatch(
    xml2::xml_find_first(doc, ".//soap:Fault", ns),
    warning = function(w) xml2::xml_missing()
  )

  if (is_xml_missing(fault_node)) {
    fault_node <- tryCatch(
      xml2::xml_find_first(doc, ".//env:Fault", ns),
      warning = function(w) xml2::xml_missing()
    )
  }

  if (is_xml_missing(fault_node)) {
    fault_node <- xml2::xml_find_first(doc, ".//*[local-name()='Fault']")
  }

  if (!is_xml_missing(fault_node)) {
    fault <- soap_parse_fault(fault_node, ns = ns)
    stop(soap_fault_condition(
      code = fault$code,
      reason = fault$reason,
      detail = fault$detail,
      subcode = fault$subcode,
      soap_version = fault$soap_version,
      call = NULL
    ))
  }

  httr::stop_for_status(response)
  invisible(NULL)
}

soap_parse_xsd_date <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(as.Date(NA))
  }
  if (inherits(val, "Date")) {
    return(val)
  }
  vals <- as.character(val)
  parsed <- vapply(
    vals,
    function(s) {
      if (is.na(s)) {
        return(NA_real_)
      }
      s <- trimws(s)
      if (!nzchar(s)) {
        return(NA_real_)
      }
      s <- sub("(Z|[+-][0-9]{2}:?[0-9]{2})$", "", s, ignore.case = TRUE)
      d <- tryCatch(as.Date(s, format = "%Y-%m-%d"), error = function(e) as.Date(NA))
      as.numeric(d)
    },
    numeric(1),
    USE.NAMES = FALSE
  )
  as.Date(parsed, origin = "1970-01-01")
}

soap_parse_xsd_datetime <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  if (inherits(val, "POSIXt")) {
    out <- as.POSIXct(val)
    attr(out, "tzone") <- "UTC"
    return(out)
  }
  vals <- as.character(val)
  parsed <- vapply(
    vals,
    function(s) {
      if (is.na(s)) {
        return(NA_real_)
      }
      s <- trimws(s)
      if (!nzchar(s)) {
        return(NA_real_)
      }
      offset_sec <- 0
      if (grepl("[Zz]$", s)) {
        s <- sub("[Zz]$", "", s)
      } else if (grepl("([+-])([0-9]{2}):?([0-9]{2})$", s)) {
        m <- regexec("([+-])([0-9]{2}):?([0-9]{2})$", s)
        parts <- regmatches(s, m)[[1]]
        sign <- if (parts[2] == "-") -1 else 1
        offset_sec <- sign * (as.numeric(parts[3]) * 3600 + as.numeric(parts[4]) * 60)
        s <- sub("([+-])([0-9]{2}):?([0-9]{2})$", "", s)
      }
      dt <- as.POSIXct(s, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
      if (is.na(dt)) {
        dt <- as.POSIXct(s, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
      }
      if (is.na(dt)) {
        return(NA_real_)
      }
      as.numeric(dt) - offset_sec
    },
    numeric(1),
    USE.NAMES = FALSE
  )
  as.POSIXct(parsed, origin = "1970-01-01", tz = "UTC")
}

soap_convert_builtin_type <- function(val, type_name) {
  local_type <- gsub("^.*:", "", type_name)
  if (is.list(val)) {
    primitive_types <- c(
      "int", "integer", "long", "short", "byte",
      "decimal", "float", "double", "boolean", "string",
      "date", "dateTime"
    )
    if (local_type %in% primitive_types) {
      val <- unlist(val)
    } else {
      return(val)
    }
  }

  switch(
    local_type,
    "int" = as.integer(val),
    "integer" = as.integer(val),
    "long" = bit64::as.integer64(val),
    "short" = as.integer(val),
    "byte" = as.integer(val),
    "decimal" = as.numeric(val),
    "float" = as.numeric(val),
    "double" = as.numeric(val),
    "boolean" = {
      if (is.null(val) || length(val) == 0L) {
        NA
      } else if (is.logical(val)) {
        val
      } else {
        val_chr <- tolower(trimws(as.character(val)))
        res <- rep(FALSE, length(val_chr))
        res[is.na(val)] <- NA
        res[!is.na(val) & (val_chr == "true" | val_chr == "1")] <- TRUE
        res
      }
    },
    "string" = as.character(val),
    "date" = soap_parse_xsd_date(val),
    "dateTime" = soap_parse_xsd_datetime(val),
    val
  )
}

soap_deserialize_dynamic <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL
) {
  children <- xml2::xml_children(node)

  if (length(children) == 0L) {
    val <- xml2::xml_text(node)
    converted <- soap_convert_builtin_type(val, type_name)
    if (!is.null(instantiate_leaf)) {
      parsed <- tryCatch(instantiate_leaf(type_name, converted), error = function(e) NULL)
      if (!is.null(parsed)) {
        return(parsed)
      }
    }
    return(converted)
  }

  res <- list()
  for (child in children) {
    child_name <- xml2::xml_name(child)
    local_child_name <- gsub("^.*:", "", child_name)

    child_val <- soap_deserialize(
      child,
      local_child_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    )

    if (!local_child_name %in% names(res)) {
      res[[local_child_name]] <- child_val
    } else {
      current <- res[[local_child_name]]
      if (inherits(current, "soap_object") || is.atomic(current)) {
        res[[local_child_name]] <- list(current, child_val)
      } else {
        res[[local_child_name]][[length(current) + 1L]] <- child_val
      }
    }
  }

  attrs <- xml2::xml_attrs(node)
  if (length(attrs) > 0L) {
    attributes(res) <- c(attributes(res), as.list(attrs))
  }

  if (!is.null(instantiate_complex)) {
    parsed <- tryCatch(instantiate_complex(type_name, res), error = function(e) NULL)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      return(parsed)
    }
  }

  class(res) <- c("soap_object", "list")
  attr(res, "soap_type") <- type_name
  res
}

soap_deserialize <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL
) {
  if (is.null(schema[[type_name]])) {
    if (length(xml2::xml_children(node)) == 0L) {
      val <- xml2::xml_text(node)
      return(soap_convert_builtin_type(val, type_name))
    }
    return(soap_deserialize_dynamic(
      node,
      type_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    ))
  }

  type_def <- schema[[type_name]]

  if (type_def$kind == "simple") {
    val <- xml2::xml_text(node)
    base_type <- if (!is.null(type_def$base)) type_def$base else "xsd:string"
    return(soap_convert_builtin_type(val, base_type))
  }

  if (type_def$kind == "element") {
    if (!is.null(type_def$type) && type_def$type != type_name && type_def$type != "") {
      return(soap_deserialize(
        node,
        type_def$type,
        schema,
        instantiate_complex = instantiate_complex,
        instantiate_leaf = instantiate_leaf
      ))
    }
    return(soap_deserialize_dynamic(
      node,
      type_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    ))
  }

  obj <- list()

  for (attr_name in names(type_def$attributes)) {
    attr_val <- xml2::xml_attr(node, attr_name)
    if (!is.na(attr_val)) {
      attr_type <- type_def$attributes[[attr_name]]$type
      obj[[attr_name]] <- soap_convert_builtin_type(attr_val, attr_type)
    } else {
      obj[[attr_name]] <- NA
    }
  }

  if (isTRUE(type_def$simple_content)) {
    val_field <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
    raw_text <- xml2::xml_text(node)
    base_type <- if (!is.null(type_def$base)) type_def$base else "xsd:string"
    if (!is.null(schema[[base_type]]) && identical(schema[[base_type]]$kind, "simple")) {
      base_type <- if (!is.null(schema[[base_type]]$base)) schema[[base_type]]$base else "xsd:string"
    }
    if (!nzchar(trimws(raw_text)) && !identical(gsub("^.*:", "", base_type), "string")) {
      raw_text <- NA_character_
    }
    obj[[val_field]] <- soap_convert_builtin_type(raw_text, base_type)
  }

  children <- xml2::xml_children(node)
  child_names <- xml2::xml_name(children)
  for (elem_name in names(type_def$elements)) {
    elem_def <- type_def$elements[[elem_name]]
    matching_children <- children[child_names == elem_name]

    if (length(matching_children) == 0L) {
      if (!is.na(elem_def$maxOccurs) && elem_def$maxOccurs == "unbounded") {
        obj[[elem_name]] <- list()
      } else {
        obj[[elem_name]] <- NA
      }
      next
    }

    child_vals <- lapply(matching_children, function(child) {
      soap_deserialize(
        child,
        elem_def$type,
        schema,
        instantiate_complex = instantiate_complex,
        instantiate_leaf = instantiate_leaf
      )
    })

    if (!is.na(elem_def$maxOccurs) && elem_def$maxOccurs == "unbounded") {
      obj[[elem_name]] <- child_vals
    } else {
      obj[[elem_name]] <- child_vals[[1]]
    }
  }

  if (!is.null(instantiate_complex)) {
    parsed <- tryCatch(instantiate_complex(type_name, obj), error = function(e) NULL)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      return(parsed)
    }
  }

  class(obj) <- c("soap_object", "list")
  attr(obj, "soap_type") <- type_name
  attr(obj, "soap_attrs") <- names(type_def$attributes)
  if (isTRUE(type_def$simple_content)) {
    attr(obj, "soap_simple_content") <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
  }
  obj
}

soap_extract_response_object <- function(content, schema, deserialize_fn) {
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

  response_node <- body_children[[1]]
  response_name <- xml2::xml_name(response_node)
  local_name <- gsub("^.*:", "", response_name)

  if (!is.null(schema[[response_name]])) {
    return(deserialize_fn(response_node, response_name))
  }
  if (!is.null(schema[[local_name]])) {
    return(deserialize_fn(response_node, local_name))
  }

  content
}
