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

soap_is_missing_value <- function(value) {
  is.null(value) ||
    (!is.raw(value) && is.atomic(value) && (length(value) == 0L || (length(value) == 1L && is.na(value))))
}

soap_elem_is_repeated <- function(elem_def) {
  if (is.null(elem_def)) {
    return(FALSE)
  }
  max_occ <- elem_def$maxOccurs
  if (is.null(max_occ) || length(max_occ) != 1L || is.na(max_occ)) {
    return(FALSE)
  }
  max_str <- trimws(as.character(max_occ))
  if (identical(max_str, "unbounded")) {
    return(TRUE)
  }
  parsed <- suppressWarnings(as.numeric(max_str))
  !is.na(parsed) && parsed > 1
}

soap_resolve_xsd_type_info <- function(type_key, schema = NULL, ns = NULL, visited = character(0)) {
  cur <- type_key
  cur_ns <- ns
  xsd_ns <- soap_xsd_ns_uri()
  list_builtins <- c("NMTOKENS", "IDREFS", "ENTITIES")

  while (soap_is_nonempty_scalar(cur) && !cur %in% visited) {
    visited <- c(visited, cur)
    pq <- soap_parse_qname(cur)
    local <- if (!is.null(pq)) pq$local else as.character(cur)
    is_xsd_ns <- !is.null(pq) && identical(pq$ns, xsd_ns)

    if (is_xsd_ns || (is.null(schema) && nzchar(local))) {
      return(list(
        builtin = local,
        is_list = local %in% list_builtins,
        def = NULL,
        key = NULL,
        ns = NULL
      ))
    }

    cand <- if (!is.null(schema)) {
      soap_resolve_candidate(cur, ns = cur_ns, schema = schema, domain = "types_first")
    } else {
      NULL
    }
    if (is.null(cand)) {
      if (!is.null(pq) && identical(pq$ns, "") && local %in% c(soap_builtin_xsd_types(), list_builtins, "anyType")) {
        return(list(
          builtin = local,
          is_list = local %in% list_builtins,
          def = NULL,
          key = NULL,
          ns = NULL
        ))
      }
      return(list(builtin = NULL, is_list = FALSE, def = NULL, key = NULL, ns = NULL))
    }

    tdef <- cand$def
    if (identical(tdef$kind, "simple")) {
      if (isTRUE(tdef$is_list)) {
        item_info <- soap_resolve_xsd_type_info(
          soap_first_nonempty(tdef$base_qname, tdef$base),
          schema = schema,
          ns = tdef$base_ns,
          visited = visited
        )
        return(list(
          builtin = item_info$builtin,
          is_list = TRUE,
          def = tdef,
          key = cand$key,
          ns = cand$ns
        ))
      }
      next_t <- soap_first_nonempty(tdef$base_qname, tdef$base)
      if (!soap_is_nonempty_scalar(next_t)) {
        return(list(builtin = NULL, is_list = FALSE, def = tdef, key = cand$key, ns = cand$ns))
      }
      # Preserve the leaf simpleType def (for enum validation) while resolving builtin base
      inner <- soap_resolve_xsd_type_info(next_t, schema = schema, ns = tdef$base_ns, visited = visited)
      return(list(
        builtin = inner$builtin,
        is_list = inner$is_list,
        def = tdef,
        key = cand$key,
        ns = cand$ns
      ))
    }

    if (identical(tdef$kind, "element")) {
      cur <- soap_first_nonempty(tdef$type_qname, tdef$type)
      cur_ns <- NULL
      next
    }

    if (identical(tdef$kind, "complex") && isTRUE(tdef$simple_content)) {
      base_info <- soap_resolve_xsd_type_info(
        soap_first_nonempty(tdef$base_qname, tdef$base),
        schema = schema,
        ns = tdef$base_ns,
        visited = visited
      )
      return(list(
        builtin = base_info$builtin,
        is_list = base_info$is_list,
        def = tdef,
        key = cand$key,
        ns = cand$ns
      ))
    }

    return(list(builtin = NULL, is_list = FALSE, def = tdef, key = cand$key, ns = cand$ns))
  }

  list(builtin = NULL, is_list = FALSE, def = NULL, key = NULL, ns = NULL)
}

soap_format_scalar <- function(value, xsd_type = NULL, field_name = NULL, call = parent.frame()) {
  if (is.raw(value)) {
    return(soap_base64_encode(value))
  }
  if (is.logical(value)) {
    return(tolower(as.character(value)))
  }
  if (inherits(value, "POSIXt")) {
    ct <- as.POSIXct(value, tz = "UTC")
    formatted <- format(ct + 1e-6, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
    return(sub("(?:(\\.[0-9]*[1-9])0+|\\.0+)Z$", "\\1Z", formatted))
  }
  if (inherits(value, "Date")) {
    return(format(value, "%Y-%m-%d"))
  }
  if (inherits(value, "integer64")) {
    return(as.character(value))
  }
  if (is.numeric(value)) {
    if (length(value) == 1L && is.na(value) && !is.nan(value)) {
      return(NA_character_)
    }
    local_type <- if (soap_is_nonempty_scalar(xsd_type)) {
      pq <- soap_parse_qname(xsd_type)
      if (!is.null(pq)) pq$local else as.character(xsd_type)
    } else {
      NULL
    }
    int_types <- c(
      "int", "integer", "long", "short", "byte",
      "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
      "nonNegativeInteger", "positiveInteger", "nonPositiveInteger", "negativeInteger"
    )
    if (!is.null(local_type) && local_type %in% int_types) {
      if (!is.finite(value) || value != trunc(value)) {
        label <- if (soap_is_nonempty_scalar(field_name)) {
          sprintf("Field '%s'", field_name)
        } else {
          "Value"
        }
        soap_abort_type(
          soap_escape_cli_braces(sprintf(
            "%s expects an integer XSD type ('%s'), but got %s.",
            label,
            local_type,
            as.character(value)
          )),
          call = call
        )
      }
      return(formatC(value, format = "f", digits = 0))
    }
    if (identical(local_type, "decimal")) {
      if (!is.finite(value)) {
        label <- if (soap_is_nonempty_scalar(field_name)) {
          sprintf("Field '%s'", field_name)
        } else {
          "Value"
        }
        soap_abort_type(
          soap_escape_cli_braces(sprintf(
            "%s expects a finite XSD decimal value, but got %s.",
            label,
            as.character(value)
          )),
          call = call
        )
      }
      # Use 15 significant digits for xsd:decimal to avoid binary64 representation
      # noise (e.g. 0.1 + 0.2 -> 0.3); xsd:double uses 17 digits for exact round-trip.
      return(format(value, scientific = FALSE, digits = 15, trim = TRUE))
    }
    if (identical(local_type, "float") || identical(local_type, "double")) {
      if (is.nan(value)) {
        return("NaN")
      }
      if (is.infinite(value)) {
        return(if (value > 0) "INF" else "-INF")
      }
      return(sprintf("%.17g", value))
    }
    if (is.nan(value)) {
      return("NaN")
    }
    if (is.infinite(value)) {
      return(if (value > 0) "INF" else "-INF")
    }
    if (value == trunc(value) && abs(value) < 2^53) {
      return(formatC(value, format = "f", digits = 0))
    }
    return(format(value, digits = 15, scientific = FALSE, trim = TRUE))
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

soap_format_attr_value <- function(attr_val, attr_name, attr_def = NULL, schema = NULL, call = parent.frame()) {
  attr_info <- if (!is.null(attr_def)) {
    soap_resolve_xsd_type_info(
      soap_first_nonempty(attr_def$type_qname, attr_def$type),
      schema = schema
    )
  } else {
    list(builtin = NULL, is_list = FALSE, def = NULL)
  }

  if (!is.raw(attr_val) && length(attr_val) > 1L) {
    if (!isTRUE(attr_info$is_list)) {
      soap_abort_type(
        soap_escape_cli_braces(sprintf(
          "Attribute '%s' accepts a single value but received %d values.",
          attr_name,
          length(attr_val)
        )),
        call = call
      )
    }
    if (
      !is.null(attr_info$def) &&
        identical(attr_info$def$kind, "simple") &&
        !is.null(attr_info$def$values) &&
        length(attr_info$def$values) > 0L
    ) {
      soap_validate_enum(attr_val, attr_info$def$values, attr_name, call = call)
    }
    parts <- vapply(
      attr_val[!is.na(attr_val)],
      function(item) soap_format_scalar(item, xsd_type = attr_info$builtin, field_name = attr_name, call = call),
      character(1)
    )
    return(paste(parts, collapse = " "))
  }

  if (
    !is.null(attr_info$def) &&
      identical(attr_info$def$kind, "simple") &&
      !is.null(attr_info$def$values) &&
      length(attr_info$def$values) > 0L
  ) {
    soap_validate_enum(attr_val, attr_info$def$values, attr_name, call = call)
  }
  soap_format_scalar(attr_val, xsd_type = attr_info$builtin, field_name = attr_name, call = call)
}

soap_apply_soap_attrs <- function(
  node,
  value,
  attribute_form_default = "unqualified",
  target_namespace_prefix = "tns",
  attr_ns = NULL,
  type_def = NULL,
  schema = NULL,
  call = parent.frame()
) {
  soap_attrs <- attr(value, "soap_attrs")
  has_schema_attrs <- !is.null(type_def) && !is.null(type_def$attributes) && length(type_def$attributes) > 0L
  if (!has_schema_attrs && (is.null(soap_attrs) || length(soap_attrs) == 0L)) {
    return(invisible(NULL))
  }

  prefix <- if (identical(attribute_form_default, "qualified")) {
    soap_ensure_ns_prefix(node, attr_ns, default_prefix = target_namespace_prefix)
  } else {
    target_namespace_prefix
  }

  attr_names <- if (has_schema_attrs) {
    extra_attrs <- if (!is.null(soap_attrs)) setdiff(soap_attrs, names(type_def$attributes)) else character(0)
    c(names(type_def$attributes), extra_attrs)
  } else {
    soap_attrs
  }

  for (attr_name in attr_names) {
    attr_val <- value[[attr_name]]
    if (soap_is_missing_value(attr_val) || soap_is_nil(attr_val)) {
      next
    }
    attr_def <- if (has_schema_attrs) type_def$attributes[[attr_name]] else NULL
    attr_str <- soap_format_attr_value(
      attr_val,
      attr_name = attr_name,
      attr_def = attr_def,
      schema = schema,
      call = call
    )
    full_attr_name <- if (identical(attribute_form_default, "qualified")) {
      paste0(prefix, ":", attr_name)
    } else {
      attr_name
    }
    xml2::xml_attr(node, full_attr_name) <- attr_str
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
  elem_def = NULL,
  call = parent.frame()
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

  is_missing_val <- soap_is_missing_value(value)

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

  elem_type_key <- if (!is.null(elem_def)) {
    soap_first_nonempty(elem_def$type_qname, elem_def$type)
  } else {
    NULL
  }
  elem_type_info <- if (soap_is_nonempty_scalar(elem_type_key)) {
    soap_resolve_xsd_type_info(elem_type_key, schema = schema)
  } else {
    list(builtin = NULL, is_list = FALSE, def = NULL, key = NULL, ns = NULL)
  }

  is_unnamed_list <- is.list(value) &&
    !inherits(value, "soap_object") &&
    (is.null(names(value)) || all(names(value) == ""))
  is_multi_atomic <- !is.list(value) && !is.raw(value) && is.atomic(value) && length(value) > 1L

  # Repeated elements: unnamed lists or non-raw atomic vectors with length > 1
  # (except xsd:list simpleTypes with maxOccurs = 1, which space-join into a single node).
  if (is_unnamed_list || (is_multi_atomic && !isTRUE(elem_type_info$is_list))) {
    if (!is.null(elem_def) && !soap_elem_is_repeated(elem_def) && length(value) > 1L) {
      soap_abort_type(
        soap_escape_cli_braces(sprintf(
          "Field '%s' accepts a single value but got %d.",
          name,
          length(value)
        )),
        call = call
      )
    }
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
        elem_def = elem_def,
        call = call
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
    obj_info <- if (!is.null(schema) && soap_is_nonempty_scalar(soap_type)) {
      soap_resolve_xsd_type_info(soap_type, schema = schema, ns = soap_ns)
    } else {
      elem_type_info
    }
    obj_type_def <- obj_info$def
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
    if (is.null(simple_field) && !is.null(obj_type_def) && isTRUE(obj_type_def$simple_content)) {
      simple_field <- if (!is.null(obj_type_def$value_field)) obj_type_def$value_field else "value"
    }
    if (!is.null(simple_field) && length(simple_field) == 1L && !is.na(simple_field)) {
      if (!is.null(obj_type_def) && isTRUE(getOption("soapr.strict_fields", TRUE))) {
        attr_names <- if (!is.null(obj_type_def$attributes)) names(obj_type_def$attributes) else character(0)
        soap_attrs_attr <- attr(value, "soap_attrs")
        valid_fields <- unique(c(
          simple_field,
          attr_names,
          if (!is.null(soap_attrs_attr)) soap_attrs_attr else character(0)
        ))
        val_names <- names(value)
        if (!is.null(val_names)) {
          extra_names <- setdiff(val_names[nzchar(val_names)], valid_fields)
          if (length(extra_names) > 0L) {
            valid_str <- paste(valid_fields, collapse = ", ")
            extra_str <- paste(sprintf("'%s'", extra_names), collapse = ", ")
            soap_abort_type(
              soap_escape_cli_braces(c(
                sprintf("Unknown field(s) %s for element '%s'.", extra_str, name),
                "i" = paste0("Valid fields: ", valid_str)
              )),
              call = call
            )
          }
        }
      }
      base_type_info <- if (!is.null(obj_type_def)) {
        soap_resolve_xsd_type_info(
          soap_first_nonempty(obj_type_def$base_qname, obj_type_def$base),
          schema = schema,
          ns = obj_type_def$base_ns
        )
      } else {
        list(builtin = NULL)
      }
      text_val <- value[[simple_field]]
      text_str <- if (!soap_is_missing_value(text_val) && !soap_is_nil(text_val)) {
        soap_format_scalar(text_val, xsd_type = base_type_info$builtin, field_name = name, call = call)
      } else {
        NULL
      }
      child <- soap_add_namespaced_child(parent, name, node_ns, text = text_str)
      soap_apply_soap_attrs(
        child,
        value,
        child_afd,
        target_namespace_prefix,
        attr_ns = child_tns,
        type_def = obj_type_def,
        schema = schema,
        call = call
      )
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
    soap_apply_soap_attrs(
      child,
      value,
      child_afd,
      target_namespace_prefix,
      attr_ns = child_tns,
      type_def = obj_type_def,
      schema = schema,
      call = call
    )
    soap_attrs <- attr(value, "soap_attrs")

    if (!is.null(obj_type_def) && identical(obj_type_def$kind, "complex")) {
      # Note: type_def$elements is a named list keyed by local name; a sequence that
      # repeats the same element name in non-adjacent positions (<a><b/><a/>) cannot
      # be represented and is out of scope.
      elem_names <- if (!is.null(obj_type_def$elements)) names(obj_type_def$elements) else character(0)
      attr_names <- if (!is.null(obj_type_def$attributes)) names(obj_type_def$attributes) else character(0)
      valid_fields <- unique(c(elem_names, attr_names, if (!is.null(soap_attrs)) soap_attrs else character(0)))
      val_names <- names(value)
      extra_names <- if (!is.null(val_names)) {
        setdiff(val_names[nzchar(val_names)], valid_fields)
      } else {
        character(0)
      }
      if (length(extra_names) > 0L && isTRUE(getOption("soapr.strict_fields", TRUE))) {
        valid_str <- if (length(valid_fields) > 0L) paste(valid_fields, collapse = ", ") else "(none)"
        extra_str <- paste(sprintf("'%s'", extra_names), collapse = ", ")
        soap_abort_type(
          soap_escape_cli_braces(c(
            sprintf("Unknown field(s) %s for element '%s'.", extra_str, name),
            "i" = paste0("Valid fields: ", valid_str)
          )),
          call = call
        )
      }

      for (key in elem_names) {
        nested_elem_def <- obj_type_def$elements[[key]]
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
          elem_def = nested_elem_def,
          call = call
        )
      }
      if (length(extra_names) > 0L) {
        for (key in extra_names) {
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
            elem_def = NULL,
            call = call
          )
        }
      }
    } else {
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
            elem_def = nested_elem_def,
            call = call
          )
        }
      }
    }
  } else {
    if (
      !is.null(elem_type_info$def) &&
        identical(elem_type_info$def$kind, "simple") &&
        !is.null(elem_type_info$def$values) &&
        length(elem_type_info$def$values) > 0L
    ) {
      soap_validate_enum(value, elem_type_info$def$values, name, call = call)
    }
    if (isTRUE(elem_type_info$is_list) && !is.raw(value) && length(value) > 1L) {
      parts <- vapply(
        value[!is.na(value)],
        function(item) soap_format_scalar(item, xsd_type = elem_type_info$builtin, field_name = name, call = call),
        character(1)
      )
      val_str <- paste(parts, collapse = " ")
    } else {
      val_str <- soap_format_scalar(value, xsd_type = elem_type_info$builtin, field_name = name, call = call)
    }
    soap_add_namespaced_child(parent, name, node_ns, text = val_str)
  }
  invisible(NULL)
}
