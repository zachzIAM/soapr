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

soap_base64_encode <- function(raw_vec, call = parent.frame()) {
  if (is.character(raw_vec) && length(raw_vec) == 1L) {
    raw_vec <- charToRaw(enc2utf8(raw_vec))
  }
  if (!is.raw(raw_vec)) {
    soap_abort("{.fn soap_base64_encode} requires a {.cls raw} vector.", call = call)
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

soap_base64_decode <- function(b64_str, call = parent.frame()) {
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
    soap_abort("Invalid base64 string length.", call = call)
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
    soap_abort("Invalid base64 character encountered.", call = call)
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

  eff_efd <- soap_first_nonempty(elem_def$element_form_default, element_form_default)

  if (soap_is_nil(value) || (is_missing_val && isTRUE(elem_def$nillable) && soap_elem_is_required(elem_def))) {
    node_ns <- soap_resolve_node_ns(
      ns = effective_ns,
      element_form_default = eff_efd,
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
    element_form_default = eff_efd,
    target_namespace = elem_tns
  )

  if (is.list(value)) {
    soap_type <- attr(value, "soap_type")
    soap_ns <- attr(value, "soap_ns")
    obj_cand <- if (!is.null(schema) && soap_is_nonempty_scalar(soap_type)) {
      soap_resolve_candidate(soap_type, ns = soap_ns, schema = schema, domain = "types_first")
    } else {
      NULL
    }
    obj_type_def <- if (!is.null(obj_cand)) obj_cand$def else NULL
    child_tns <- if (
      !is.null(obj_type_def$target_namespace) &&
        length(obj_type_def$target_namespace) == 1L &&
        !is.na(obj_type_def$target_namespace) &&
        nzchar(obj_type_def$target_namespace)
    ) {
      obj_type_def$target_namespace
    } else if (soap_is_nonempty_scalar(soap_ns)) {
      soap_ns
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
    expected_type_key <- if (!is.null(elem_def)) soap_first_nonempty(elem_def$type_qname, elem_def$type) else NULL
    actual_qname <- soap_format_qname(soap_type, soap_ns)
    if (
      !is.null(soap_type) &&
        !is.null(expected_type_key) &&
        !identical(soap_type, expected_type_key) &&
        !identical(actual_qname, expected_type_key) &&
        soap_is_subtype(soap_type, expected_type_key, schema, actual_ns = soap_ns)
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
