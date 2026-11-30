is_xml_missing <- function(node) {
  inherits(node, "xml_missing")
}

#' Create an Explicit SOAP Nil Sentinel
#'
#' Returns a sentinel object that serializes as \code{xsi:nil="true"} for
#' nillable XML elements in SOAP requests.
#'
#' @return An object of class \code{"soap_nil"}.
#' @export
soap_nil <- function() {
  structure(list(), class = "soap_nil")
}

soap_is_nil <- function(x) {
  inherits(x, "soap_nil")
}

soap_base64_encode <- function(raw_vec) {
  if (is.character(raw_vec) && length(raw_vec) == 1L) {
    raw_vec <- charToRaw(enc2utf8(raw_vec))
  }
  if (!is.raw(raw_vec)) {
    stop("soap_base64_encode() requires a raw vector", call. = FALSE)
  }
  n <- length(raw_vec)
  if (n == 0L) {
    return("")
  }
  alphabet <- c(LETTERS, letters, as.character(0:9), "+", "/")
  bytes <- as.integer(raw_vec)
  rem <- n %% 3L
  pad <- if (rem == 0L) 0L else 3L - rem
  if (pad > 0L) {
    bytes <- c(bytes, rep(0L, pad))
  }
  m <- matrix(bytes, nrow = 3L)
  b1 <- m[1L, ]
  b2 <- m[2L, ]
  b3 <- m[3L, ]
  c1 <- bitwShiftR(b1, 2L)
  c2 <- bitwOr(bitwShiftL(bitwAnd(b1, 3L), 4L), bitwShiftR(b2, 4L))
  c3 <- bitwOr(bitwShiftL(bitwAnd(b2, 15L), 2L), bitwShiftR(b3, 6L))
  c4 <- bitwAnd(b3, 63L)
  idx <- as.integer(rbind(c1, c2, c3, c4)) + 1L
  chars <- alphabet[idx]
  if (pad > 0L) {
    chars[(length(chars) - pad + 1L):length(chars)] <- "="
  }
  paste(chars, collapse = "")
}

soap_base64_decode <- function(b64_str) {
  if (is.raw(b64_str)) {
    return(b64_str)
  }
  if (is.null(b64_str) || length(b64_str) == 0L || (length(b64_str) == 1L && is.na(b64_str))) {
    return(NULL)
  }
  s <- gsub("[[:space:]]+", "", paste(as.character(b64_str), collapse = ""))
  if (!nzchar(s)) {
    return(raw(0))
  }
  if ((nchar(s) %% 4L) != 0L) {
    stop("Invalid base64 string length", call. = FALSE)
  }
  alphabet <- c(LETTERS, letters, as.character(0:9), "+", "/")
  chars <- strsplit(s, "", fixed = TRUE)[[1]]
  n_chars <- length(chars)
  pad <- sum(chars[c(n_chars - 1L, n_chars)] == "=")
  vals <- match(chars, alphabet) - 1L
  if (pad > 0L) {
    vals[(length(vals) - pad + 1L):length(vals)] <- 0L
  }
  if (any(is.na(vals))) {
    stop("Invalid base64 character encountered", call. = FALSE)
  }
  m <- matrix(vals, nrow = 4L)
  v1 <- m[1L, ]
  v2 <- m[2L, ]
  v3 <- m[3L, ]
  v4 <- m[4L, ]
  b1 <- bitwOr(bitwShiftL(v1, 2L), bitwShiftR(v2, 4L))
  b2 <- bitwOr(bitwShiftL(bitwAnd(v2, 15L), 4L), bitwShiftR(v3, 2L))
  b3 <- bitwOr(bitwShiftL(bitwAnd(v3, 3L), 6L), v4)
  out <- as.integer(rbind(b1, b2, b3))
  if (pad > 0L) {
    out <- out[seq_len(length(out) - pad)]
  }
  as.raw(out)
}

soap_format_scalar <- function(value) {
  if (is.raw(value)) {
    return(soap_base64_encode(value))
  }
  if (is.logical(value)) {
    return(tolower(as.character(value)))
  }
  if (inherits(value, "POSIXt")) {
    return(format(as.POSIXct(value, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  }
  if (inherits(value, "Date")) {
    return(format(value, "%Y-%m-%d"))
  }
  as.character(value)
}

soap_get_in_scope_ns <- function(node) {
  bindings <- character(0)
  cur <- node
  while (inherits(cur, "xml_node") && xml2::xml_type(cur) == "element") {
    attrs <- xml2::xml_attrs(cur)
    if (length(attrs) > 0L) {
      attr_names <- names(attrs)
      ns_idx <- which(startsWith(attr_names, "xmlns:"))
      for (i in ns_idx) {
        prefix <- sub("^xmlns:", "", attr_names[[i]])
        if (nzchar(prefix) && !prefix %in% names(bindings)) {
          bindings[[prefix]] <- unname(attrs[[i]])
        }
      }
    }
    cur <- xml2::xml_parent(cur)
  }
  bindings
}

soap_ensure_ns_prefix <- function(node, ns_uri, default_prefix = "tns") {
  if (is.null(ns_uri) || length(ns_uri) != 1L || is.na(ns_uri) || !nzchar(ns_uri)) {
    return(default_prefix)
  }
  in_scope <- soap_get_in_scope_ns(node)
  if (length(in_scope) > 0L) {
    ns_names <- names(in_scope)
    ns_vals <- as.character(in_scope)
    matched <- which(ns_vals == ns_uri)
    if (length(matched) > 0L) {
      if (default_prefix %in% ns_names[matched]) {
        return(default_prefix)
      }
      return(ns_names[matched[1L]])
    }
  }
  used <- if (length(in_scope) > 0L) names(in_scope) else character(0)
  prefix <- if (!default_prefix %in% used) {
    default_prefix
  } else {
    i <- 1L
    while (paste0("ns", i) %in% used) {
      i <- i + 1L
    }
    paste0("ns", i)
  }
  xml2::xml_attr(node, paste0("xmlns:", prefix)) <- ns_uri
  prefix
}

soap_is_subtype <- function(actual_type, expected_type, schema) {
  if (identical(actual_type, expected_type)) {
    return(TRUE)
  }
  if (
    is.null(schema) ||
      is.null(actual_type) ||
      is.null(expected_type) ||
      !nzchar(actual_type) ||
      !nzchar(expected_type)
  ) {
    return(FALSE)
  }
  cur <- actual_type
  visited <- character(0)
  while (!is.null(cur) && !is.na(cur) && nzchar(cur) && !cur %in% visited) {
    visited <- c(visited, cur)
    tdef <- schema[[cur]]
    if (is.null(tdef) || is.null(tdef$base) || is.na(tdef$base) || !nzchar(tdef$base)) {
      return(FALSE)
    }
    base_name <- gsub("^.*:", "", tdef$base)
    if (identical(base_name, expected_type)) {
      return(TRUE)
    }
    cur <- base_name
  }
  FALSE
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
  target_namespace_prefix = "tns",
  attr_ns = NULL
) {
  soap_attrs <- attr(value, "soap_attrs")
  if (is.null(soap_attrs)) {
    return(invisible(NULL))
  }
  prefix <- if (identical(attribute_form_default, "qualified")) {
    soap_ensure_ns_prefix(node, attr_ns, default_prefix = target_namespace_prefix)
  } else {
    target_namespace_prefix
  }
  for (attr_name in soap_attrs) {
    attr_val <- value[[attr_name]]
    if (
      !is.null(attr_val) &&
        !soap_is_nil(attr_val) &&
        (is.raw(attr_val) || (length(attr_val) > 0L && !is.null(attr_val[[1]]) && !is.na(attr_val[[1]])))
    ) {
      attr_str <- soap_format_scalar(attr_val)
      full_attr_name <- if (identical(attribute_form_default, "qualified")) {
        paste0(prefix, ":", attr_name)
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

soap_elem_is_required <- function(elem_def) {
  if (is.null(elem_def)) {
    return(FALSE)
  }
  min_occ <- elem_def$minOccurs
  if (is.null(min_occ) || length(min_occ) != 1L || is.na(min_occ) || !nzchar(trimws(as.character(min_occ)))) {
    return(TRUE)
  }
  parsed <- suppressWarnings(as.integer(min_occ))
  !is.na(parsed) && parsed > 0L
}

soap_build_xml_node <- function(
  parent,
  name,
  value,
  ns = NULL,
  element_form_default = "unqualified",
  attribute_form_default = "unqualified",
  target_namespace = NULL,
  target_namespace_prefix = "tns",
  schema = NULL,
  elem_def = NULL
) {
  elem_tns <- if (
    !is.null(elem_def$target_namespace) &&
      length(elem_def$target_namespace) == 1L &&
      !is.na(elem_def$target_namespace) &&
      nzchar(elem_def$target_namespace)
  ) {
    elem_def$target_namespace
  } else {
    target_namespace
  }
  effective_ns <- if (!is.null(ns)) {
    ns
  } else if (isTRUE(elem_def$is_ref) && !is.null(elem_tns) && nzchar(elem_tns)) {
    elem_tns
  } else {
    NULL
  }

  is_missing_val <- is.null(value) ||
    (!is.raw(value) && is.atomic(value) && length(value) == 1L && is.na(value))

  if (soap_is_nil(value) || (is_missing_val && isTRUE(elem_def$nillable) && soap_elem_is_required(elem_def))) {
    node_ns <- soap_resolve_node_ns(
      ns = effective_ns,
      element_form_default = element_form_default,
      target_namespace = elem_tns
    )
    child <- soap_add_namespaced_child(parent, name, node_ns)
    xsi_prefix <- soap_ensure_ns_prefix(
      child,
      "http://www.w3.org/2001/XMLSchema-instance",
      default_prefix = "xsi"
    )
    xml2::xml_attr(child, paste0(xsi_prefix, ":nil")) <- "true"
    return(invisible(NULL))
  }

  if (is_missing_val) {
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
        target_namespace_prefix = target_namespace_prefix,
        schema = schema,
        elem_def = elem_def
      )
    }
    return(invisible(NULL))
  }

  node_ns <- soap_resolve_node_ns(
    ns = effective_ns,
    element_form_default = element_form_default,
    target_namespace = elem_tns
  )

  if (is.list(value)) {
    soap_type <- attr(value, "soap_type")
    obj_type_def <- if (!is.null(schema) && !is.null(soap_type)) schema[[soap_type]] else NULL
    child_tns <- if (
      !is.null(obj_type_def$target_namespace) &&
        length(obj_type_def$target_namespace) == 1L &&
        !is.na(obj_type_def$target_namespace) &&
        nzchar(obj_type_def$target_namespace)
    ) {
      obj_type_def$target_namespace
    } else {
      target_namespace
    }
    child_efd <- if (!is.null(obj_type_def$element_form_default)) {
      obj_type_def$element_form_default
    } else {
      element_form_default
    }
    child_afd <- if (!is.null(obj_type_def$attribute_form_default)) {
      obj_type_def$attribute_form_default
    } else {
      attribute_form_default
    }

    simple_field <- attr(value, "soap_simple_content")
    if (!is.null(simple_field) && length(simple_field) == 1L && !is.na(simple_field)) {
      text_val <- value[[simple_field]]
      text_str <- if (
        !is.null(text_val) &&
          !soap_is_nil(text_val) &&
          (is.raw(text_val) ||
             (length(text_val) > 0L && !(is.atomic(text_val) && length(text_val) == 1L && is.na(text_val))))
      ) {
        soap_format_scalar(text_val)
      } else {
        NULL
      }
      child <- soap_add_namespaced_child(parent, name, node_ns, text = text_str)
      soap_apply_soap_attrs(child, value, child_afd, target_namespace_prefix, attr_ns = child_tns)
      return(invisible(NULL))
    }

    child <- soap_add_namespaced_child(parent, name, node_ns)
    if (
      !is.null(soap_type) &&
        !is.null(elem_def$type) &&
        !identical(soap_type, elem_def$type) &&
        soap_is_subtype(soap_type, elem_def$type, schema)
    ) {
      xsi_prefix <- soap_ensure_ns_prefix(
        child,
        "http://www.w3.org/2001/XMLSchema-instance",
        default_prefix = "xsi"
      )
      type_prefix <- soap_ensure_ns_prefix(child, child_tns, default_prefix = target_namespace_prefix)
      xml2::xml_attr(child, paste0(xsi_prefix, ":type")) <- paste0(type_prefix, ":", soap_type)
    }
    soap_apply_soap_attrs(child, value, child_afd, target_namespace_prefix, attr_ns = child_tns)
    soap_attrs <- attr(value, "soap_attrs")

    for (key in names(value)) {
      if (!key %in% soap_attrs) {
        nested_elem_def <- if (!is.null(obj_type_def$elements)) obj_type_def$elements[[key]] else NULL
        soap_build_xml_node(
          child,
          key,
          value[[key]],
          ns = NULL,
          element_form_default = child_efd,
          attribute_form_default = child_afd,
          target_namespace = child_tns,
          target_namespace_prefix = target_namespace_prefix,
          schema = schema,
          elem_def = nested_elem_def
        )
      }
    }
  } else {
    val_str <- soap_format_scalar(value)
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

soap_apply_config <- function(req, config = NULL) {
  if (is.null(config)) {
    return(req)
  }
  if (!is.function(config) && !is.list(config)) {
    stop("config must be NULL, a function, or a list", call. = FALSE)
  }

  if (is.function(config)) {
    req <- config(req)
    if (!inherits(req, "httr2_request")) {
      stop("config modifier function must return an httr2_request object", call. = FALSE)
    }
    return(req)
  }

  if (length(config) > 0L) {
    if (!is.null(config$headers) && length(config$headers) > 0L) {
      req <- do.call(httr2::req_headers, c(list(.req = req), as.list(config$headers)))
    }
    if (!is.null(config$timeout) && length(config$timeout) == 1L && !is.na(config$timeout)) {
      req <- httr2::req_timeout(req, config$timeout)
    }
    if (!is.null(config$options) && length(config$options) > 0L) {
      req <- do.call(httr2::req_options, c(list(.req = req), as.list(config$options)))
    }
    if (!is.null(config$proxy) && length(config$proxy) > 0L) {
      req <- do.call(httr2::req_proxy, c(list(req = req), as.list(config$proxy)))
    }
    if (!is.null(config$retry) && length(config$retry) > 0L) {
      req <- do.call(httr2::req_retry, c(list(req = req), as.list(config$retry)))
    }
  }

  req
}

soap_build_request <- function(
  url,
  action = "",
  soap_version = "1.1",
  body_xml = "",
  config = NULL
) {
  action_val <- if (is.null(action) || length(action) != 1L || is.na(action)) "" else action
  ct <- soap_content_type(action = action_val, soap_version = soap_version)

  req <- httr2::request(url)
  req <- httr2::req_method(req, "POST")
  if (identical(soap_version, "1.2")) {
    req <- httr2::req_headers(req, "Content-Type" = ct)
  } else {
    req <- httr2::req_headers(req, SOAPAction = action_val, "Content-Type" = ct)
  }
  req <- httr2::req_body_raw(req, body_xml, type = ct)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

  soap_apply_config(req, config)
}

soap_deserialize_response <- function(response) {
  content_type <- httr2::resp_header(response, "Content-Type")
  if (
    !is.null(content_type) &&
      length(content_type) > 0L &&
      !is.na(content_type[[1]]) &&
      nzchar(trimws(content_type[[1]])) &&
      !grepl("xml", content_type[[1]], ignore.case = TRUE)
  ) {
    stop("Response is not XML")
  }

  if (!httr2::resp_has_body(response)) {
    return(NULL)
  }

  body_text <- httr2::resp_body_string(response, encoding = "UTF-8")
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
    httr2::resp_check_status(response)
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

  httr2::resp_check_status(response)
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

soap_parse_nonneg_integer <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(NA_integer_)
  }
  if (inherits(val, "integer64")) {
    return(val)
  }
  parsed_int <- suppressWarnings(as.integer(val))
  non_na_input <- !is.na(val) & nzchar(trimws(as.character(val)))
  if (any(non_na_input & is.na(parsed_int))) {
    return(bit64::as.integer64(val))
  }
  parsed_int
}

soap_convert_builtin_type <- function(val, type_name) {
  local_type <- gsub("^.*:", "", type_name)
  if (is.list(val)) {
    primitive_types <- c(
      "int", "integer", "long", "short", "byte",
      "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
      "nonNegativeInteger", "positiveInteger",
      "decimal", "float", "double", "boolean", "string",
      "date", "dateTime", "base64Binary"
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
    "unsignedByte" = as.integer(val),
    "unsignedShort" = as.integer(val),
    "unsignedInt" = bit64::as.integer64(val),
    "unsignedLong" = bit64::as.integer64(val),
    "nonNegativeInteger" = soap_parse_nonneg_integer(val),
    "positiveInteger" = soap_parse_nonneg_integer(val),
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
    "base64Binary" = soap_base64_decode(val),
    val
  )
}

soap_is_xsi_nil <- function(node) {
  nil_attr <- xml2::xml_attr(
    node,
    "xsi:nil",
    ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")
  )
  if (is.na(nil_attr)) {
    nil_attr <- xml2::xml_attr(node, "xsi:nil")
  }
  !is.na(nil_attr) && tolower(trimws(nil_attr)) %in% c("true", "1")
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
  if (is.na(xsi_type) || !nzchar(trimws(xsi_type))) {
    return(NULL)
  }
  local_type <- gsub("^.*:", "", trimws(xsi_type))
  if (!is.null(schema) && !is.null(schema[[local_type]])) {
    return(local_type)
  }
  builtin_types <- c(
    "int", "integer", "long", "short", "byte",
    "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
    "nonNegativeInteger", "positiveInteger",
    "decimal", "float", "double", "boolean", "string",
    "date", "dateTime", "base64Binary"
  )
  if (local_type %in% builtin_types) {
    return(local_type)
  }
  NULL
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
  xsi_type <- soap_resolve_xsi_type(node, schema)
  if (!is.null(xsi_type) && !identical(xsi_type, type_name)) {
    type_name <- xsi_type
  }

  if (soap_is_xsi_nil(node)) {
    resolved_type <- type_name
    visited_nil <- character(0)
    while (
      !is.null(schema[[resolved_type]]) &&
        identical(schema[[resolved_type]]$kind, "element") &&
        !is.null(schema[[resolved_type]]$type) &&
        !resolved_type %in% visited_nil
    ) {
      visited_nil <- c(visited_nil, resolved_type)
      resolved_type <- schema[[resolved_type]]$type
    }
    nil_def <- schema[[resolved_type]]
    if (!is.null(nil_def) && identical(nil_def$kind, "complex")) {
      return(NULL)
    }
    if (!is.null(nil_def) && identical(nil_def$kind, "simple")) {
      base_type <- if (!is.null(nil_def$base)) nil_def$base else "xsd:string"
      return(soap_convert_builtin_type(NA, base_type))
    }
    return(soap_convert_builtin_type(NA, resolved_type))
  }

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
  null_fields <- character(0)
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
    } else if (is.null(child_vals[[1]])) {
      obj[elem_name] <- list(NULL)
      null_fields <- c(null_fields, elem_name)
    } else {
      obj[[elem_name]] <- child_vals[[1]]
    }
  }

  if (!is.null(instantiate_complex)) {
    parsed <- tryCatch(instantiate_complex(type_name, obj), error = function(e) NULL)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      for (nf in null_fields) {
        parsed[nf] <- list(NULL)
      }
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

soap_format_operation_args <- function(op_name, op_def, schema) {
  input_elem <- if (
    !is.null(op_def$input_element) &&
      length(op_def$input_element) == 1L &&
      !is.na(op_def$input_element) &&
      nzchar(op_def$input_element)
  ) {
    op_def$input_element
  } else {
    op_name
  }
  op_type <- if (!is.null(schema)) schema[[input_elem]] else NULL
  if (!is.null(op_type) && identical(op_type$kind, "complex")) {
    elems <- op_type$elements
    if (is.null(elems) || length(elems) == 0L) {
      return(list())
    }
    res <- list()
    for (nm in names(elems)) {
      elem <- elems[[nm]]
      t_str <- if (
        !is.null(elem$type) &&
          length(elem$type) == 1L &&
          !is.na(elem$type) &&
          nzchar(elem$type)
      ) {
        elem$type
      } else {
        "any"
      }
      if (!is.null(elem$maxOccurs) && !is.na(elem$maxOccurs) && identical(elem$maxOccurs, "unbounded")) {
        t_str <- paste0(t_str, "[]")
      }
      res[[nm]] <- list(name = nm, type = t_str, minOccurs = elem$minOccurs, maxOccurs = elem$maxOccurs)
    }
    return(res)
  }
  if (!is.null(op_type) && identical(op_type$kind, "element")) {
    arg_nm <- if (!is.null(op_type$name) && nzchar(op_type$name)) op_type$name else input_elem
    t_str <- if (!is.null(op_type$type) && nzchar(op_type$type)) op_type$type else "any"
    out <- list()
    out[[arg_nm]] <- list(name = arg_nm, type = t_str, minOccurs = NA, maxOccurs = NA)
    return(out)
  }
  list()
}

soap_format_op_signature <- function(op_name, op_def, schema) {
  args_info <- soap_format_operation_args(op_name, op_def, schema)
  if (length(args_info) == 0L) {
    return(sprintf("%s()", op_name))
  }
  parts <- vapply(
    args_info,
    function(a) sprintf("%s: %s", a$name, a$type),
    character(1),
    USE.NAMES = FALSE
  )
  sprintf("%s(%s)", op_name, paste(parts, collapse = ", "))
}

soap_print_client_summary <- function(
  url,
  soap_version,
  headers_count,
  operations,
  schema,
  title = "<Client>",
  service_name = NULL,
  port_name = NULL,
  max_ops = 20L
) {
  ver <- if (!is.null(soap_version) && length(soap_version) == 1L && !is.na(soap_version) && nzchar(soap_version)) {
    soap_version
  } else {
    "1.1"
  }
  ep <- if (!is.null(url) && length(url) == 1L && !is.na(url) && nzchar(url)) url else "(none)"
  cat(title, "\n", sep = "")
  if (!is.null(service_name) && length(service_name) == 1L && !is.na(service_name) && nzchar(service_name)) {
    cat(sprintf("  Service:    %s\n", service_name))
  }
  if (!is.null(port_name) && length(port_name) == 1L && !is.na(port_name) && nzchar(port_name)) {
    cat(sprintf("  Port:       %s (SOAP %s)\n", port_name, ver))
  } else {
    cat(sprintf("  SOAP:       %s\n", ver))
  }
  cat(sprintf("  Endpoint:   %s\n", ep))
  cat(sprintf("  Headers:    %d attached\n", as.integer(headers_count)))

  op_names <- if (!is.null(operations)) names(operations) else character(0)
  n_ops <- length(op_names)
  cat(sprintf("  Operations (%d):\n", n_ops))
  if (n_ops == 0L) {
    cat("    (none)\n")
    return(invisible(NULL))
  }

  shown <- op_names[seq_len(min(n_ops, max_ops))]
  for (nm in shown) {
    cat(sprintf("    - %s\n", soap_format_op_signature(nm, operations[[nm]], schema)))
  }
  if (n_ops > max_ops) {
    cat(sprintf("    ... and %d more (use $describe_operation(name) to inspect)\n", n_ops - max_ops))
  }
  invisible(NULL)
}

soap_describe_operation <- function(op_name, op_def, schema) {
  if (is.null(op_def)) {
    stop(sprintf("Operation '%s' not found", op_name), call. = FALSE)
  }
  sig <- soap_format_op_signature(op_name, op_def, schema)
  args_info <- soap_format_operation_args(op_name, op_def, schema)
  action_str <- if (
    !is.null(op_def$action) &&
      length(op_def$action) == 1L &&
      !is.na(op_def$action) &&
      nzchar(op_def$action)
  ) {
    op_def$action
  } else {
    "(none)"
  }

  cat(sprintf("<Operation: %s>\n", op_name))
  cat(sprintf("  Signature:  %s\n", sig))
  cat(sprintf("  SOAPAction: %s\n", action_str))
  if (!is.null(op_def$input_message) && length(op_def$input_message) == 1L && !is.na(op_def$input_message)) {
    cat(sprintf("  Input:      %s\n", op_def$input_message))
  }
  if (!is.null(op_def$output_message) && length(op_def$output_message) == 1L && !is.na(op_def$output_message)) {
    cat(sprintf("  Output:     %s\n", op_def$output_message))
  }
  if (
    !is.null(op_def$documentation) &&
      length(op_def$documentation) == 1L &&
      !is.na(op_def$documentation) &&
      nzchar(trimws(op_def$documentation))
  ) {
    cat(sprintf("  Docs:       %s\n", trimws(op_def$documentation)))
  }
  if (length(args_info) > 0L) {
    cat("  Arguments:\n")
    for (a in args_info) {
      cat(sprintf("    - %s: %s\n", a$name, a$type))
    }
  }
  invisible(list(
    name = op_name,
    signature = sig,
    action = op_def$action,
    input_message = op_def$input_message,
    output_message = op_def$output_message,
    documentation = op_def$documentation,
    args = args_info
  ))
}

soap_print_factory_summary <- function(schema, title = "<Factory>", max_per_kind = 10L) {
  type_names <- if (!is.null(schema)) names(schema) else character(0)
  kinds <- if (length(type_names) > 0L) {
    vapply(
      type_names,
      function(nm) {
        k <- schema[[nm]]$kind
        if (!is.null(k) && length(k) == 1L && !is.na(k)) k else "unknown"
      },
      character(1),
      USE.NAMES = FALSE
    )
  } else {
    character(0)
  }

  complex_names <- type_names[kinds == "complex"]
  simple_names <- type_names[kinds == "simple"]
  element_names <- type_names[kinds == "element"]

  cat(title, "\n", sep = "")
  cat(sprintf(
    "  Types: %d (%d complex, %d simple, %d element)\n",
    length(type_names),
    length(complex_names),
    length(simple_names),
    length(element_names)
  ))

  print_cat <- function(label, nms) {
    if (length(nms) == 0L) {
      return(invisible(NULL))
    }
    shown <- nms[seq_len(min(length(nms), max_per_kind))]
    suffix <- if (length(nms) > max_per_kind) sprintf(", ... (+%d more)", length(nms) - max_per_kind) else ""
    cat(sprintf("  %-8s %s%s\n", paste0(label, ":"), paste(shown, collapse = ", "), suffix))
  }

  print_cat("Complex", complex_names)
  print_cat("Simple", simple_names)
  print_cat("Element", element_names)
  invisible(NULL)
}

soap_describe_type <- function(type_name, schema) {
  if (is.null(schema) || is.null(schema[[type_name]])) {
    stop(sprintf("Type '%s' not found", type_name), call. = FALSE)
  }
  td <- schema[[type_name]]
  kind <- if (!is.null(td$kind) && length(td$kind) == 1L && !is.na(td$kind)) td$kind else "unknown"
  cat(sprintf("<Type: %s (%s)>\n", type_name, kind))
  if (!is.null(td$base) && length(td$base) == 1L && !is.na(td$base) && nzchar(td$base)) {
    cat(sprintf("  Base: %s\n", td$base))
  }
  if (!is.null(td$type) && length(td$type) == 1L && !is.na(td$type) && nzchar(td$type)) {
    cat(sprintf("  Type: %s\n", td$type))
  }
  if (!is.null(td$values) && length(td$values) > 0L) {
    cat(sprintf("  Values: %s\n", paste(td$values, collapse = ", ")))
  }
  if (!is.null(td$attributes) && length(td$attributes) > 0L) {
    cat("  Attributes:\n")
    for (anm in names(td$attributes)) {
      at <- td$attributes[[anm]]$type
      at_str <- if (!is.null(at) && length(at) == 1L && !is.na(at)) at else "any"
      cat(sprintf("    - @%s: %s\n", anm, at_str))
    }
  }
  if (!is.null(td$elements) && length(td$elements) > 0L) {
    cat("  Elements:\n")
    for (enm in names(td$elements)) {
      el <- td$elements[[enm]]
      et <- if (!is.null(el$type) && length(el$type) == 1L && !is.na(el$type)) el$type else "any"
      occ <- if (!is.null(el$maxOccurs) && !is.na(el$maxOccurs) && identical(el$maxOccurs, "unbounded")) {
        " [unbounded]"
      } else {
        ""
      }
      cat(sprintf("    - %s: %s%s\n", enm, et, occ))
    }
  }
  invisible(td)
}

soap_format_object_value <- function(val, max_len = 60L) {
  if (is.null(val)) {
    return("NULL")
  }
  if (inherits(val, "soap_object")) {
    st <- attr(val, "soap_type")
    st_label <- if (!is.null(st) && length(st) == 1L && !is.na(st) && nzchar(st)) st else "unknown"
    return(sprintf("<soap_object:%s>", st_label))
  }
  if (is.list(val)) {
    if (length(val) == 0L) {
      return("list()")
    }
    return(sprintf("<list of %d>", length(val)))
  }
  if (length(val) == 0L) {
    return(paste0(typeof(val), "(0)"))
  }
  if (length(val) == 1L && is.na(val)) {
    return("NA")
  }
  if (inherits(val, "POSIXt")) {
    return(paste(format(val, "%Y-%m-%d %H:%M:%S %Z", usetz = TRUE), collapse = ", "))
  }
  if (inherits(val, "Date")) {
    return(paste(format(val, "%Y-%m-%d"), collapse = ", "))
  }
  if (length(val) > 1L) {
    head_vals <- as.character(val[seq_len(min(length(val), 3L))])
    suffix <- if (length(val) > 3L) ", ..." else ""
    txt <- paste0("[", paste(head_vals, collapse = ", "), suffix, "]")
    if (nchar(txt) > max_len) {
      txt <- paste0(substr(txt, 1L, max_len - 3L), "...")
    }
    return(txt)
  }
  if (is.character(val)) {
    txt <- val
    if (nchar(txt) > max_len) {
      txt <- paste0(substr(txt, 1L, max_len - 3L), "...")
    }
    return(sprintf('"%s"', txt))
  }
  as.character(val)
}

soap_print_object <- function(x) {
  soap_type <- attr(x, "soap_type")
  type_label <- if (!is.null(soap_type) && length(soap_type) == 1L && !is.na(soap_type) && nzchar(soap_type)) {
    soap_type
  } else {
    "unknown"
  }
  cat(sprintf("<soap_object: %s>\n", type_label))

  soap_attrs <- attr(x, "soap_attrs")
  if (is.null(soap_attrs)) {
    soap_attrs <- character(0)
  }
  all_names <- names(x)
  if (is.null(all_names)) {
    all_names <- character(0)
  }
  attr_names <- intersect(soap_attrs, all_names)
  field_names <- setdiff(all_names, soap_attrs)

  if (length(attr_names) > 0L) {
    cat("  Attributes:\n")
    for (anm in attr_names) {
      cat(sprintf("    @%s: %s\n", anm, soap_format_object_value(x[[anm]])))
    }
  }
  if (length(field_names) > 0L) {
    cat("  Fields:\n")
    for (fnm in field_names) {
      cat(sprintf("    %s: %s\n", fnm, soap_format_object_value(x[[fnm]])))
    }
  }
  if (length(attr_names) == 0L && length(field_names) == 0L) {
    cat("  (empty)\n")
  }
  invisible(x)
}
