soap_is_nonempty_scalar <- function(x) {
  !is.null(x) && length(x) == 1L && !is.na(x) && nzchar(as.character(x))
}

soap_first_nonempty <- function(a, b = NULL) {
  if (soap_is_nonempty_scalar(a)) as.character(a) else b
}

soap_xsd_ns_uri <- function() {
  "http://www.w3.org/2001/XMLSchema"
}

soap_builtin_xsd_types <- function() {
  c(
    "int", "integer", "long", "short", "byte",
    "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
    "nonNegativeInteger", "positiveInteger",
    "decimal", "float", "double", "boolean", "string",
    "date", "dateTime", "base64Binary"
  )
}

soap_format_qname <- function(local_name, ns = NULL) {
  if (!soap_is_nonempty_scalar(local_name)) {
    return(NULL)
  }
  loc <- trimws(as.character(local_name))
  if (grepl("^\\{[^}]+\\}.+$", loc)) {
    return(loc)
  }
  if (soap_is_nonempty_scalar(ns)) {
    ns_str <- trimws(as.character(ns))
    if (nzchar(ns_str)) {
      return(sprintf("{%s}%s", ns_str, loc))
    }
  }
  loc
}

soap_parse_qname <- function(name) {
  if (!soap_is_nonempty_scalar(name)) {
    return(NULL)
  }
  s <- trimws(as.character(name))
  m <- regexec("^\\{([^}]+)\\}(.+)$", s)
  parts <- regmatches(s, m)[[1]]
  if (length(parts) == 3L) {
    return(list(
      ns = parts[2L],
      prefix = NULL,
      local = parts[3L],
      qname = s,
      is_expanded = TRUE
    ))
  }
  colon_pos <- regexpr(":", s, fixed = TRUE)[1L]
  if (colon_pos > 0L) {
    prefix <- substr(s, 1L, colon_pos - 1L)
    local <- substr(s, colon_pos + 1L, nchar(s))
    return(list(
      ns = NULL,
      prefix = prefix,
      local = local,
      qname = NULL,
      is_expanded = FALSE
    ))
  }
  list(
    ns = NULL,
    prefix = NULL,
    local = s,
    qname = NULL,
    is_expanded = FALSE
  )
}

soap_get_node_ns_map <- function(node) {
  prefixes <- character(0)
  default_ns <- NULL
  cur <- node
  while (inherits(cur, "xml_node") && xml2::xml_type(cur) == "element") {
    attrs <- xml2::xml_attrs(cur)
    if (length(attrs) > 0L) {
      attr_names <- names(attrs)
      for (i in seq_along(attrs)) {
        an <- attr_names[[i]]
        if (identical(an, "xmlns") && is.null(default_ns)) {
          default_ns <- unname(attrs[[i]])
        } else if (startsWith(an, "xmlns:")) {
          prefix <- sub("^xmlns:", "", an)
          if (nzchar(prefix) && !prefix %in% names(prefixes)) {
            prefixes[[prefix]] <- unname(attrs[[i]])
          }
        }
      }
    }
    cur <- xml2::xml_parent(cur)
  }
  list(prefixes = prefixes, default = default_ns)
}

soap_node_ns_uri <- function(node) {
  if (!inherits(node, "xml_node")) {
    return(NULL)
  }
  uri <- tryCatch(xml2::xml_find_chr(node, "namespace-uri(.)"), error = function(e) "")
  if (soap_is_nonempty_scalar(uri)) trimws(uri) else NULL
}

soap_resolve_xml_qname <- function(raw_qname, node = NULL, schema_ns = NULL) {
  parsed <- soap_parse_qname(raw_qname)
  if (is.null(parsed)) {
    return(NULL)
  }
  if (isTRUE(parsed$is_expanded)) {
    return(parsed)
  }
  ns_map <- if (!is.null(node) && inherits(node, "xml_node")) {
    soap_get_node_ns_map(node)
  } else {
    list(prefixes = character(0), default = NULL)
  }

  if (!is.null(parsed$prefix)) {
    resolved_uri <- NULL
    if (parsed$prefix %in% names(ns_map$prefixes)) {
      resolved_uri <- unname(ns_map$prefixes[[parsed$prefix]])
    } else if (!is.null(schema_ns) && parsed$prefix %in% names(schema_ns)) {
      resolved_uri <- unname(schema_ns[[parsed$prefix]])
    } else if (parsed$prefix %in% c("xsd", "xs")) {
      resolved_uri <- soap_xsd_ns_uri()
    }
    if (soap_is_nonempty_scalar(resolved_uri)) {
      return(list(
        ns = resolved_uri,
        prefix = parsed$prefix,
        local = parsed$local,
        qname = soap_format_qname(parsed$local, resolved_uri),
        is_expanded = FALSE
      ))
    }
    return(list(
      ns = NULL,
      prefix = parsed$prefix,
      local = parsed$local,
      qname = parsed$local,
      is_expanded = FALSE
    ))
  }

  if (soap_is_nonempty_scalar(ns_map$default)) {
    return(list(
      ns = ns_map$default,
      prefix = NULL,
      local = parsed$local,
      qname = soap_format_qname(parsed$local, ns_map$default),
      is_expanded = FALSE
    ))
  }

  list(
    ns = NULL,
    prefix = NULL,
    local = parsed$local,
    qname = parsed$local,
    is_expanded = FALSE
  )
}

soap_entry_local <- function(def, key = NULL) {
  if (!is.null(def) && soap_is_nonempty_scalar(def$name)) {
    return(as.character(def$name))
  }
  pq <- soap_parse_qname(key)
  if (!is.null(pq)) pq$local else key
}

soap_entry_ns <- function(def, key = NULL) {
  if (!is.null(def) && soap_is_nonempty_scalar(def$target_namespace)) {
    return(as.character(def$target_namespace))
  }
  pq <- soap_parse_qname(key)
  if (!is.null(pq)) pq$ns else NULL
}

soap_as_registry <- function(schema) {
  if (is.null(schema)) {
    return(structure(
      list(
        types = list(),
        elements = list(),
        namespaces = character(0),
        prefix_collisions = list()
      ),
      class = "soapr_schema_registry"
    ))
  }
  if (inherits(schema, "soapr_schema_registry")) {
    return(schema)
  }
  reg <- attr(schema, "soapr_registry")
  if (!is.null(reg) && is.list(reg)) {
    return(reg)
  }

  types <- list()
  elements <- list()
  schema_names <- names(schema)
  for (i in seq_along(schema)) {
    k <- if (!is.null(schema_names)) schema_names[[i]] else NULL
    def <- schema[[i]]
    if (!is.list(def)) {
      next
    }
    loc <- soap_entry_local(def, k)
    tns <- soap_entry_ns(def, k)
    qk <- soap_format_qname(loc, tns)
    if (identical(def$kind, "element") || isTRUE(def$is_element)) {
      elements[[qk]] <- def
    } else {
      types[[qk]] <- def
    }
  }

  structure(
    list(
      types = types,
      elements = elements,
      namespaces = character(0),
      prefix_collisions = list()
    ),
    class = "soapr_schema_registry"
  )
}

soap_collect_candidates <- function(registry, prefer_elements = FALSE) {
  candidates <- list()
  type_keys <- names(registry$types)
  elem_keys <- names(registry$elements)

  for (k in type_keys) {
    def <- registry$types[[k]]
    candidates[[length(candidates) + 1L]] <- list(
      key = k,
      local = soap_entry_local(def, k),
      ns = soap_entry_ns(def, k),
      domain = "type",
      kind = soap_first_nonempty(def$kind, "complex"),
      def = def
    )
  }

  for (k in elem_keys) {
    def <- registry$elements[[k]]
    same_key_in_types <- k %in% type_keys
    if (
      !prefer_elements &&
        same_key_in_types &&
        identical(def$kind, "element") &&
        identical(soap_first_nonempty(def$type_qname, def$type), k)
    ) {
      next
    }
    candidates[[length(candidates) + 1L]] <- list(
      key = k,
      local = soap_entry_local(def, k),
      ns = soap_entry_ns(def, k),
      domain = "element",
      kind = soap_first_nonempty(def$kind, "element"),
      def = def
    )
  }
  candidates
}

soap_preferred_ns_prefix <- function(ns_uri, registry = NULL) {
  if (!soap_is_nonempty_scalar(ns_uri) || is.null(registry$namespaces)) {
    return(NULL)
  }
  ns_map <- registry$namespaces
  matched <- names(ns_map)[as.character(ns_map) == as.character(ns_uri)]
  if (length(matched) == 0L) {
    return(NULL)
  }
  non_generic <- setdiff(matched, c("tns", "xsd", "xs", "wsdl", "soap", "soap12", "http", "xsi"))
  if (length(non_generic) > 0L) {
    return(non_generic[1L])
  }
  matched[1L]
}

soap_list_namespaces <- function(schema) {
  reg <- soap_as_registry(schema)
  cands <- soap_collect_candidates(reg, prefer_elements = FALSE)
  ns_vals <- unique(unlist(lapply(cands, function(c) {
    if (soap_is_nonempty_scalar(c$ns)) c$ns else NULL
  }), use.names = FALSE))

  if (length(ns_vals) == 0L) {
    return(character(0))
  }

  pfx_names <- character(length(ns_vals))
  for (i in seq_along(ns_vals)) {
    u <- ns_vals[[i]]
    pfx <- soap_preferred_ns_prefix(u, reg)
    if (is.null(pfx) && !is.null(reg$prefix_collisions)) {
      for (col_pfx in names(reg$prefix_collisions)) {
        uris <- reg$prefix_collisions[[col_pfx]]
        if (length(uris) > 0L && identical(uris[[1L]], u) && !(col_pfx %in% pfx_names)) {
          pfx <- col_pfx
          break
        }
      }
    }
    pfx_names[[i]] <- if (soap_is_nonempty_scalar(pfx) && !(pfx %in% pfx_names)) pfx else ""
  }

  names(ns_vals) <- pfx_names
  ns_vals
}

soap_pick_candidate_by_domain <- function(matches, domain) {
  if (length(matches) == 0L) {
    return(NULL)
  }
  if (length(matches) == 1L) {
    return(matches[[1L]])
  }
  target_dom <- if (identical(domain, "elements_first")) "element" else "type"
  for (m in matches) {
    if (identical(m$domain, target_dom)) {
      return(m)
    }
  }
  matches[[1L]]
}

soap_resolve_candidate <- function(
  name,
  ns = NULL,
  schema = NULL,
  domain = c("types_first", "elements_first", "both"),
  error_on_missing = FALSE,
  error_on_ambiguous = FALSE,
  call_hint = NULL
) {
  domain <- match.arg(domain)
  if (!soap_is_nonempty_scalar(name)) {
    if (error_on_missing) {
      stop("Type name must be a non-empty character string", call. = FALSE)
    }
    return(NULL)
  }

  reg <- soap_as_registry(schema)
  cands <- soap_collect_candidates(reg, prefer_elements = identical(domain, "elements_first"))
  pq <- soap_parse_qname(name)
  if (is.null(pq)) {
    if (error_on_missing) {
      stop(sprintf("Type '%s' not found", name), call. = FALSE)
    }
    return(NULL)
  }

  # Explicit ns argument
  if (soap_is_nonempty_scalar(ns)) {
    target_ns <- trimws(as.character(ns))
    if (!is.null(pq$ns) && !identical(pq$ns, target_ns)) {
      stop(
        sprintf(
          "Conflicting namespace for '%s': '{%s}' vs ns = '%s'",
          pq$local,
          pq$ns,
          target_ns
        ),
        call. = FALSE
      )
    }
    matches <- Filter(function(c) identical(c$local, pq$local) && identical(c$ns, target_ns), cands)
    if (length(matches) == 0L && target_ns %in% names(reg$namespaces)) {
      mapped_ns <- unname(reg$namespaces[[target_ns]])
      matches <- Filter(function(c) identical(c$local, pq$local) && identical(c$ns, mapped_ns), cands)
    }
    if (length(matches) > 0L) {
      return(soap_pick_candidate_by_domain(matches, domain))
    }
    if (error_on_missing) {
      other <- Filter(function(c) identical(c$local, pq$local), cands)
      if (length(other) > 0L) {
        avail <- unique(vapply(
          other,
          function(c) if (soap_is_nonempty_scalar(c$ns)) c$ns else "(no namespace)",
          character(1)
        ))
        stop(
          sprintf(
            "Type '%s' not found in namespace '%s'. Available namespace(s) for '%s': %s",
            pq$local,
            target_ns,
            pq$local,
            paste(avail, collapse = ", ")
          ),
          call. = FALSE
        )
      }
      stop(sprintf("Type '%s' not found in namespace '%s'", pq$local, target_ns), call. = FALSE)
    }
    return(NULL)
  }

  # Expanded QName: {ns}local
  if (isTRUE(pq$is_expanded)) {
    matches <- Filter(function(c) identical(c$local, pq$local) && identical(c$ns, pq$ns), cands)
    if (length(matches) > 0L) {
      return(soap_pick_candidate_by_domain(matches, domain))
    }
    if (error_on_missing) {
      other <- Filter(function(c) identical(c$local, pq$local), cands)
      if (length(other) > 0L) {
        avail <- unique(vapply(
          other,
          function(c) soap_format_qname(c$local, c$ns),
          character(1)
        ))
        stop(
          sprintf(
            "Type '%s' not found. Available definition(s): %s",
            name,
            paste(avail, collapse = ", ")
          ),
          call. = FALSE
        )
      }
      stop(sprintf("Type '%s' not found", name), call. = FALSE)
    }
    return(NULL)
  }

  # Prefixed QName: prefix:local
  if (!is.null(pq$prefix)) {
    prefix_uris <- character(0)
    if (!is.null(reg$prefix_collisions) && pq$prefix %in% names(reg$prefix_collisions)) {
      prefix_uris <- unique(as.character(reg$prefix_collisions[[pq$prefix]]))
    } else if (!is.null(reg$namespaces) && pq$prefix %in% names(reg$namespaces)) {
      prefix_uris <- unname(reg$namespaces[[pq$prefix]])
    }
    if (length(prefix_uris) > 0L) {
      matches <- Filter(
        function(c) identical(c$local, pq$local) && !is.null(c$ns) && c$ns %in% prefix_uris,
        cands
      )
      ns_vals <- unique(vapply(
        matches,
        function(c) if (soap_is_nonempty_scalar(c$ns)) c$ns else "",
        character(1)
      ))
      if (length(ns_vals) == 1L) {
        return(soap_pick_candidate_by_domain(matches, domain))
      }
      if (length(ns_vals) > 1L) {
        if (error_on_ambiguous) {
          stop(
            soap_format_ambiguous_error(pq$local, matches, reg, call_hint = call_hint),
            call. = FALSE
          )
        }
        return(NULL)
      }
      if (error_on_missing) {
        stop(sprintf("Type '%s' not found", name), call. = FALSE)
      }
      return(NULL)
    }
    # Legacy fallback if literal prefixed key exists directly in schema
    if (!is.null(schema) && !is.null(schema[[name]])) {
      def <- schema[[name]]
      return(list(
        key = name,
        local = soap_entry_local(def, name),
        ns = soap_entry_ns(def, name),
        domain = if (identical(def$kind, "element")) "element" else "type",
        kind = soap_first_nonempty(def$kind, "complex"),
        def = def
      ))
    }
    if (error_on_missing) {
      known_pfx <- if (length(reg$namespaces) > 0L) {
        paste(sprintf("%s=%s", names(reg$namespaces), as.character(reg$namespaces)), collapse = ", ")
      } else {
        "(none)"
      }
      stop(
        sprintf("Unknown namespace prefix '%s' in '%s'. Known prefixes: %s", pq$prefix, name, known_pfx),
        call. = FALSE
      )
    }
    return(NULL)
  }

  # Bare local name
  matches <- Filter(function(c) identical(c$local, pq$local), cands)
  if (length(matches) == 0L) {
    if (error_on_missing) {
      stop(sprintf("Type '%s' not found", name), call. = FALSE)
    }
    return(NULL)
  }

  distinct_ns <- unique(vapply(
    matches,
    function(c) if (soap_is_nonempty_scalar(c$ns)) c$ns else "",
    character(1)
  ))
  if (length(distinct_ns) == 1L) {
    return(soap_pick_candidate_by_domain(matches, domain))
  }

  if (error_on_ambiguous) {
    stop(
      soap_format_ambiguous_error(pq$local, matches, reg, call_hint = call_hint),
      call. = FALSE
    )
  }
  NULL
}

soap_format_ambiguous_error <- function(local_name, matches, registry = NULL, call_hint = NULL) {
  seen_qnames <- character(0)
  lines <- character(0)
  examples <- character(0)
  fn_label <- if (soap_is_nonempty_scalar(call_hint)) call_hint else "factory$create"

  for (m in matches) {
    qn <- soap_format_qname(m$local, m$ns)
    if (qn %in% seen_qnames) {
      next
    }
    seen_qnames <- c(seen_qnames, qn)
    lines <- c(lines, sprintf("  - %s (%s)", qn, m$kind))
    if (soap_is_nonempty_scalar(m$ns) && length(examples) < 4L) {
      examples <- c(
        examples,
        sprintf('  %s("%s", ns = "%s")', fn_label, m$local, m$ns),
        sprintf('  %s("%s")', fn_label, qn)
      )
      pfx <- soap_preferred_ns_prefix(m$ns, registry)
      if (soap_is_nonempty_scalar(pfx)) {
        examples <- c(examples, sprintf('  %s("%s:%s")', fn_label, pfx, m$local))
      }
    }
  }

  paste(
    c(
      sprintf("Type '%s' is ambiguous across %d namespaces:", local_name, length(seen_qnames)),
      lines,
      "Disambiguate with one of:",
      unique(examples)
    ),
    collapse = "\n"
  )
}

soap_lookup_op_element_type <- function(schema, elem_key, fallback_name = NULL) {
  if (is.null(schema) || !soap_is_nonempty_scalar(elem_key)) {
    return(NULL)
  }
  cand <- soap_resolve_candidate(elem_key, schema = schema, domain = "elements_first")
  if (is.null(cand) && soap_is_nonempty_scalar(fallback_name) && !identical(fallback_name, elem_key)) {
    cand <- soap_resolve_candidate(fallback_name, schema = schema, domain = "elements_first")
  }
  if (is.null(cand)) {
    return(NULL)
  }
  def <- cand$def
  if (identical(def$kind, "element")) {
    ref_target <- soap_first_nonempty(def$type_qname, def$type)
    if (soap_is_nonempty_scalar(ref_target)) {
      ref_cand <- soap_resolve_candidate(ref_target, schema = schema, domain = "types_first")
      if (!is.null(ref_cand) && identical(ref_cand$def$kind, "complex")) {
        resolved_def <- ref_cand$def
        if (soap_is_nonempty_scalar(def$target_namespace)) {
          resolved_def$target_namespace <- def$target_namespace
        }
        return(resolved_def)
      }
    }
  }
  def
}

soap_is_subtype <- function(actual_type, expected_type, schema, actual_ns = NULL, expected_ns = NULL) {
  if (!soap_is_nonempty_scalar(actual_type) || !soap_is_nonempty_scalar(expected_type)) {
    return(FALSE)
  }

  actual_pq <- soap_parse_qname(actual_type)
  expected_pq <- soap_parse_qname(expected_type)
  eff_actual_ns <- soap_first_nonempty(actual_ns, if (!is.null(actual_pq)) actual_pq$ns else NULL)
  eff_expected_ns <- soap_first_nonempty(expected_ns, if (!is.null(expected_pq)) expected_pq$ns else NULL)

  actual_q <- soap_format_qname(actual_pq$local, eff_actual_ns)
  expected_q <- soap_format_qname(expected_pq$local, eff_expected_ns)

  if (identical(actual_q, expected_q)) {
    return(TRUE)
  }
  if (is.null(eff_expected_ns) && identical(actual_pq$local, expected_pq$local) && is.null(eff_actual_ns)) {
    return(TRUE)
  }
  if (is.null(schema)) {
    return(FALSE)
  }

  # Resolve expected and actual canonical QNames when unambiguous in schema
  expected_cand <- soap_resolve_candidate(expected_type, ns = expected_ns, schema = schema, domain = "types_first")
  target_q <- if (!is.null(expected_cand)) expected_cand$key else expected_q
  if (identical(actual_q, target_q)) {
    return(TRUE)
  }
  if (!soap_is_nonempty_scalar(eff_actual_ns)) {
    actual_cand <- soap_resolve_candidate(actual_pq$local, schema = schema, domain = "types_first")
    if (!is.null(actual_cand) && identical(actual_cand$key, target_q)) {
      return(TRUE)
    }
  }

  cur <- actual_pq$local
  cur_ns <- eff_actual_ns
  visited <- character(0)
  while (soap_is_nonempty_scalar(cur)) {
    visit_key <- soap_format_qname(cur, cur_ns)
    if (visit_key %in% visited) {
      break
    }
    visited <- c(visited, visit_key)
    cand <- soap_resolve_candidate(cur, ns = cur_ns, schema = schema, domain = "types_first")
    if (is.null(cand)) {
      break
    }
    tdef <- cand$def
    raw_base <- soap_first_nonempty(tdef$base_qname, tdef$base)
    if (!soap_is_nonempty_scalar(raw_base)) {
      break
    }
    base_pq <- soap_parse_qname(raw_base)
    base_ns <- soap_first_nonempty(tdef$base_ns, if (!is.null(base_pq)) base_pq$ns else NULL)
    base_q <- soap_format_qname(base_pq$local, base_ns)
    if (identical(base_q, target_q)) {
      return(TRUE)
    }
    if (!soap_is_nonempty_scalar(base_ns) && !soap_is_nonempty_scalar(soap_entry_ns(NULL, target_q))) {
      if (identical(base_pq$local, expected_pq$local)) {
        return(TRUE)
      }
    }
    cur <- base_pq$local
    cur_ns <- base_ns
  }
  FALSE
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
  pq <- soap_parse_qname(type_name)
  local_type <- if (!is.null(pq)) pq$local else ""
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
