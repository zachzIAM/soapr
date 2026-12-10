soap_is_nonempty_scalar <- function(x) {
  !is.null(x) && length(x) == 1L && !is.na(x) && nzchar(as.character(x))
}

soap_first_nonempty <- function(a, b = NULL) {
  if (soap_is_nonempty_scalar(a)) as.character(a) else b
}

soap_trim_ws <- function(x) {
  if (length(x) == 1L && is.character(x) && !is.na(x)) {
    if (
      startsWith(x, " ") || endsWith(x, " ") ||
        startsWith(x, "\t") || endsWith(x, "\t") ||
        startsWith(x, "\n") || endsWith(x, "\n") ||
        startsWith(x, "\r") || endsWith(x, "\r")
    ) {
      trimws(x)
    } else {
      x
    }
  } else {
    trimws(x)
  }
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
  loc <- soap_trim_ws(as.character(local_name))
  if (grepl("^\\{[^}]+\\}.+$", loc)) {
    return(loc)
  }
  if (soap_is_nonempty_scalar(ns)) {
    ns_str <- soap_trim_ws(as.character(ns))
    if (nzchar(ns_str)) {
      return(sprintf("{%s}%s", ns_str, loc))
    }
  }
  loc
}

.soap_qname_cache <- new.env(hash = TRUE, parent = emptyenv())

soap_parse_qname <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    return(soap_parse_qname_impl(name))
  }
  hit <- .soap_qname_cache[[name]]
  if (!is.null(hit)) {
    return(hit)
  }
  out <- soap_parse_qname_impl(name)
  if (!is.null(out)) {
    if (length(.soap_qname_cache) >= 4096L) {
      rm(list = ls(.soap_qname_cache, all.names = TRUE), envir = .soap_qname_cache)
    }
    assign(name, out, envir = .soap_qname_cache)
  }
  out
}

soap_parse_qname_impl <- function(name) {
  if (is.null(name) || length(name) != 1L || is.na(name)) {
    return(NULL)
  }
  s <- if (is.character(name)) name else as.character(name)
  n_ch <- nchar(s)
  if (n_ch == 0L) {
    return(NULL)
  }
  ws_chars <- c(" ", "\t", "\r", "\n")
  if (substr(s, 1L, 1L) %in% ws_chars || substr(s, n_ch, n_ch) %in% ws_chars) {
    s <- trimws(s)
    n_ch <- nchar(s)
    if (n_ch == 0L) {
      return(NULL)
    }
  }
  if (startsWith(s, "{")) {
    close_pos <- regexpr("}", s, fixed = TRUE)[1L]
    if (close_pos > 2L && n_ch > close_pos) {
      return(list(
        ns = substr(s, 2L, close_pos - 1L),
        prefix = NULL,
        local = substr(s, close_pos + 1L, n_ch),
        qname = s,
        is_expanded = TRUE
      ))
    }
  }
  colon_pos <- regexpr(":", s, fixed = TRUE)[1L]
  if (colon_pos > 1L && colon_pos < n_ch) {
    return(list(
      ns = NULL,
      prefix = substr(s, 1L, colon_pos - 1L),
      local = substr(s, colon_pos + 1L, n_ch),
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
  if (soap_is_nonempty_scalar(uri)) soap_trim_ws(uri) else NULL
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

soap_build_candidates <- function(registry, prefer_elements = FALSE) {
  type_keys <- names(registry$types)
  elem_keys <- names(registry$elements)
  n_max <- length(type_keys) + length(elem_keys)
  if (n_max == 0L) {
    return(list())
  }
  candidates <- vector("list", n_max)
  out_i <- 0L

  for (k in type_keys) {
    def <- registry$types[[k]]
    out_i <- out_i + 1L
    candidates[[out_i]] <- list(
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
    if (
      !prefer_elements &&
        !is.null(registry$types[[k]]) &&
        identical(def$kind, "element") &&
        identical(soap_first_nonempty(def$type_qname, def$type), k)
    ) {
      next
    }
    out_i <- out_i + 1L
    candidates[[out_i]] <- list(
      key = k,
      local = soap_entry_local(def, k),
      ns = soap_entry_ns(def, k),
      domain = "element",
      kind = soap_first_nonempty(def$kind, "element"),
      def = def
    )
  }
  if (out_i == n_max) candidates else candidates[seq_len(out_i)]
}

soap_build_domain_index <- function(registry, prefer_elements = FALSE) {
  cands <- soap_build_candidates(registry, prefer_elements = prefer_elements)
  target_dom <- if (prefer_elements) "element" else "type"
  n <- length(cands)
  if (n == 0L) {
    return(list(
      candidates = list(),
      by_qname = list(),
      by_local = list(),
      unique_local = list()
    ))
  }

  by_qname_idxs <- list()
  by_local <- list()
  for (i in seq_len(n)) {
    c <- cands[[i]]
    loc <- c$local
    if (soap_is_nonempty_scalar(loc)) {
      prev_l <- by_local[[loc]]
      by_local[[loc]] <- if (is.null(prev_l)) i else c(prev_l, i)
      if (soap_is_nonempty_scalar(c$ns)) {
        qk <- paste0("{", c$ns, "}", loc)
        prev_q <- by_qname_idxs[[qk]]
        by_qname_idxs[[qk]] <- if (is.null(prev_q)) i else c(prev_q, i)
      }
    }
  }

  pick_idx <- function(idxs) {
    if (length(idxs) == 1L) {
      return(idxs[[1L]])
    }
    for (idx in idxs) {
      if (identical(cands[[idx]]$domain, target_dom)) {
        return(idx)
      }
    }
    idxs[[1L]]
  }

  by_qname <- lapply(by_qname_idxs, pick_idx)
  unique_local <- list()
  for (loc in names(by_local)) {
    idxs <- by_local[[loc]]
    if (length(idxs) == 1L) {
      unique_local[[loc]] <- idxs[[1L]]
    } else {
      ns1 <- cands[[idxs[[1L]]]]$ns
      ns1_str <- if (soap_is_nonempty_scalar(ns1)) ns1 else ""
      all_same <- TRUE
      for (j in idxs[-1L]) {
        nsj <- cands[[j]]$ns
        nsj_str <- if (soap_is_nonempty_scalar(nsj)) nsj else ""
        if (!identical(ns1_str, nsj_str)) {
          all_same <- FALSE
          break
        }
      }
      if (all_same) {
        unique_local[[loc]] <- pick_idx(idxs)
      }
    }
  }

  list(
    candidates = cands,
    by_qname = by_qname,
    by_local = by_local,
    unique_local = unique_local
  )
}

soap_build_simple_base_index <- function(registry, types_first) {
  simple_base <- list()
  cands <- types_first$candidates
  if (length(cands) == 0L) {
    return(simple_base)
  }

  ns_map <- registry$namespaces
  collisions <- names(registry$prefix_collisions)
  unique_local <- types_first$unique_local

  for (cand in cands) {
    if (!identical(cand$kind, "simple")) {
      next
    }
    resolved <- soap_resolve_base_type_walk(cand$key, schema = registry, ns = cand$ns)
    simple_base[[cand$key]] <- resolved

    loc <- cand$local
    if (soap_is_nonempty_scalar(loc) && !identical(loc, cand$key)) {
      u_idx <- unique_local[[loc]]
      if (!is.null(u_idx) && identical(cands[[u_idx]]$key, cand$key)) {
        simple_base[[loc]] <- resolved
      }
    }

    if (soap_is_nonempty_scalar(cand$ns) && length(ns_map) > 0L) {
      matched_prefixes <- names(ns_map)[as.character(ns_map) == cand$ns]
      for (p in matched_prefixes) {
        if (soap_is_nonempty_scalar(p) && !(p %in% collisions)) {
          simple_base[[paste0(p, ":", loc)]] <- resolved
        }
      }
    }
  }

  simple_base
}

soap_index_registry <- function(registry) {
  if (is.null(registry) || !is.list(registry)) {
    return(registry)
  }
  types_first <- soap_build_domain_index(registry, prefer_elements = FALSE)
  elements_first <- soap_build_domain_index(registry, prefer_elements = TRUE)
  registry$indices <- list(
    types_first = types_first,
    elements_first = elements_first
  )
  registry$indices$simple_base <- soap_build_simple_base_index(registry, types_first)
  registry
}

soap_as_registry <- function(schema) {
  if (is.null(schema)) {
    return(soap_index_registry(structure(
      list(
        types = list(),
        elements = list(),
        namespaces = character(0),
        prefix_collisions = list()
      ),
      class = "soapr_schema_registry"
    )))
  }
  if (inherits(schema, "soapr_schema_registry")) {
    if (!is.null(schema$indices)) {
      return(schema)
    }
    return(soap_index_registry(schema))
  }
  reg <- attr(schema, "soapr_registry")
  if (!is.null(reg) && is.list(reg)) {
    if (!is.null(reg$indices)) {
      return(reg)
    }
    return(soap_index_registry(reg))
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

  soap_index_registry(structure(
    list(
      types = types,
      elements = elements,
      namespaces = character(0),
      prefix_collisions = list()
    ),
    class = "soapr_schema_registry"
  ))
}

soap_collect_candidates <- function(registry, prefer_elements = FALSE) {
  dom_key <- if (isTRUE(prefer_elements)) "elements_first" else "types_first"
  if (!is.null(registry$indices) && !is.null(registry$indices[[dom_key]])) {
    return(registry$indices[[dom_key]]$candidates)
  }
  soap_build_candidates(registry, prefer_elements = prefer_elements)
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

soap_named_chr <- function(x, nm) {
  names(x) <- rep(nm, length(x))
  x
}

soap_validate_enum <- function(val, choices, arg_name, call = parent.frame()) {
  if (
    is.null(val) ||
      length(val) == 0L ||
      soap_is_nil(val) ||
      (is.atomic(val) && length(val) == 1L && is.na(val))
  ) {
    return(invisible(val))
  }
  val_chr <- as.character(unlist(val, use.names = FALSE))
  bad_vals <- val_chr[!is.na(val_chr) & !val_chr %in% choices]
  if (length(bad_vals) > 0L) {
    bad_str <- paste(bad_vals, collapse = ", ")
    allowed_str <- paste(choices, collapse = ", ")
    soap_abort_type(
      soap_escape_cli_braces(c(
        sprintf("Invalid value '%s' for argument '%s'.", bad_str, arg_name),
        "i" = paste0("Allowed values: ", allowed_str)
      )),
      call = call
    )
  }
  invisible(val)
}

soap_enum_choices <- function(item_def, schema) {
  if (is.null(item_def)) {
    return(NULL)
  }
  type_key <- soap_first_nonempty(item_def$type_qname, item_def$type)
  if (!soap_is_nonempty_scalar(type_key)) {
    return(NULL)
  }
  type_cand <- soap_resolve_candidate(type_key, schema = schema, domain = "types_first")
  type_def <- if (!is.null(type_cand)) type_cand$def else NULL
  if (!is.null(type_def) && identical(type_def$kind, "simple") && !is.null(type_def$values)) {
    if (length(type_def$values) > 0L) {
      return(type_def$values)
    }
  }
  NULL
}

soap_max_occurs_is_repeated <- function(max_occurs) {
  if (is.null(max_occurs) || length(max_occurs) != 1L || is.na(max_occurs)) {
    return(FALSE)
  }
  if (is.numeric(max_occurs)) {
    return(max_occurs > 1)
  }
  if (identical(max_occurs, "unbounded")) {
    return(TRUE)
  }
  if (identical(max_occurs, "1") || identical(max_occurs, "0")) {
    return(FALSE)
  }
  max_str <- soap_trim_ws(as.character(max_occurs))
  if (identical(max_str, "unbounded")) {
    return(TRUE)
  }
  parsed <- suppressWarnings(as.numeric(max_str))
  !is.na(parsed) && parsed > 1
}

soap_item_is_required <- function(item_def) {
  if (is.null(item_def)) {
    return(FALSE)
  }
  if (!is.null(item_def$use) && !is.na(item_def$use)) {
    return(identical(item_def$use, "required"))
  }
  if ("minOccurs" %in% names(item_def)) {
    min_occ <- item_def$minOccurs
    if (is.null(min_occ) || length(min_occ) != 1L || is.na(min_occ) || !nzchar(soap_trim_ws(as.character(min_occ)))) {
      return(TRUE)
    }
    parsed <- suppressWarnings(as.integer(min_occ))
    return(!is.na(parsed) && parsed > 0L)
  }
  FALSE
}

soap_as_value <- function(x, type_name, ns = NULL) {
  class(x) <- c("soap_value", oldClass(x))
  if (soap_is_nonempty_scalar(type_name)) {
    attr(x, "soap_type") <- type_name
  }
  if (soap_is_nonempty_scalar(ns)) {
    attr(x, "soap_ns") <- ns
  }
  x
}

soap_abort_missing_type <- function(
  name,
  cands,
  reg = NULL,
  target_ns = NULL,
  local_name = NULL,
  unknown_prefix = NULL,
  call_hint = NULL,
  call = parent.frame()
) {
  fn_label <- if (soap_is_nonempty_scalar(call_hint)) call_hint else "factory$create"
  loc <- soap_first_nonempty(local_name, name)
  other <- if (length(cands) > 0L) Filter(function(c) identical(c$local, loc), cands) else list()
  avail_ns <- if (length(other) > 0L) {
    unique(vapply(
      other,
      function(c) if (soap_is_nonempty_scalar(c$ns)) c$ns else "(no namespace)",
      character(1)
    ))
  } else if (!is.null(reg$namespaces) && length(reg$namespaces) > 0L) {
    unique(unname(as.character(reg$namespaces)))
  } else {
    character(0)
  }

  bullets <- character(0)
  if (soap_is_nonempty_scalar(unknown_prefix)) {
    known_pfx <- if (!is.null(reg$namespaces) && length(reg$namespaces) > 0L) {
      paste(sprintf("%s=%s", names(reg$namespaces), as.character(reg$namespaces)), collapse = ", ")
    } else {
      "(none)"
    }
    bullets <- c(
      bullets,
      soap_named_chr(
        paste0("Unknown namespace prefix '", unknown_prefix, "'. Known prefixes: ", known_pfx),
        "i"
      )
    )
    msg_header <- sprintf("Type '%s' not found.", name)
  } else if (soap_is_nonempty_scalar(target_ns)) {
    msg_header <- sprintf("Type '%s' not found in namespace '%s'.", loc, target_ns)
  } else {
    msg_header <- sprintf("Type '%s' not found.", name)
  }

  if (length(other) > 0L) {
    real_ns <- avail_ns[avail_ns != "(no namespace)"]
    if (length(real_ns) > 0L) {
      bullets <- c(
        bullets,
        soap_named_chr(
          paste0("Available namespace(s) for '", loc, "': ", paste(real_ns, collapse = ", ")),
          "i"
        ),
        soap_named_chr(
          paste0(
            "Try `", fn_label, "(\"", loc, "\", ns = \"", real_ns[1], "\")` or `",
            fn_label, "(\"{", real_ns[1], "}", loc, "\")`."
          ),
          "i"
        )
      )
    } else {
      bullets <- c(
        bullets,
        soap_named_chr(paste0("Available namespace(s) for '", loc, "': ", paste(avail_ns, collapse = ", ")), "i")
      )
    }
  } else if (is.null(unknown_prefix) && length(avail_ns) > 0L) {
    bullets <- c(
      bullets,
      soap_named_chr(paste0("Available schema namespace(s): ", paste(avail_ns, collapse = ", ")), "i")
    )
  }

  msg_vec <- soap_escape_cli_braces(c(msg_header, bullets))
  soap_abort_type(
    msg_vec,
    type_name = name,
    namespaces = avail_ns[avail_ns != "(no namespace)"],
    call = call
  )
}

soap_resolve_candidate <- function(
  name,
  ns = NULL,
  schema = NULL,
  domain = c("types_first", "elements_first", "both"),
  error_on_missing = FALSE,
  error_on_ambiguous = FALSE,
  call_hint = NULL,
  call = parent.frame()
) {
  domain <- match.arg(domain)
  if (!soap_is_nonempty_scalar(name)) {
    if (error_on_missing) {
      soap_abort_type("Type name must be a non-empty character string.", type_name = NULL, call = call)
    }
    return(NULL)
  }

  pq <- soap_parse_qname(name)
  has_ns <- soap_is_nonempty_scalar(ns)
  target_ns <- if (has_ns) soap_trim_ws(as.character(ns)) else NULL
  if (has_ns && !is.null(pq) && !is.null(pq$ns) && !identical(pq$ns, target_ns)) {
    pq_ns <- pq$ns
    pq_loc <- pq$local
    soap_abort_type(
      soap_escape_cli_braces(c(
        sprintf("Conflicting namespace for '%s'.", pq_loc),
        "x" = sprintf("QName specifies '%s', while `ns` is '%s'.", pq_ns, target_ns)
      )),
      type_name = name,
      namespaces = unique(c(pq_ns, target_ns)),
      call = call
    )
  }

  # Fast-path XSD built-ins on non-error paths without indexing or scanning schema
  if (!error_on_missing && !is.null(pq)) {
    eff_ns <- if (has_ns) target_ns else pq$ns
    if (identical(eff_ns, soap_xsd_ns_uri())) {
      return(NULL)
    }
    if (!has_ns && is.null(pq$ns) && !is.null(pq$prefix) && pq$prefix %in% c("xsd", "xs")) {
      reg_meta <- if (inherits(schema, "soapr_schema_registry")) {
        schema
      } else {
        attr(schema, "soapr_registry")
      }
      ns_map <- if (!is.null(reg_meta)) reg_meta$namespaces else NULL
      mapped <- if (!is.null(ns_map) && pq$prefix %in% names(ns_map)) unname(ns_map[[pq$prefix]]) else NULL
      has_collision <- !is.null(reg_meta$prefix_collisions) && pq$prefix %in% names(reg_meta$prefix_collisions)
      is_xsd_prefix <- !has_collision && (is.null(mapped) || identical(mapped, soap_xsd_ns_uri()))
      has_literal <- !is.null(schema) && !inherits(schema, "soapr_schema_registry") && !is.null(schema[[name]])
      if (is_xsd_prefix && !has_literal) {
        return(NULL)
      }
    }
  }

  reg <- soap_as_registry(schema)
  if (is.null(pq)) {
    if (error_on_missing) {
      cands <- soap_collect_candidates(reg, prefer_elements = identical(domain, "elements_first"))
      soap_abort_missing_type(name, cands, reg = reg, call_hint = call_hint, call = call)
    }
    return(NULL)
  }

  dom_key <- if (identical(domain, "elements_first")) "elements_first" else "types_first"
  idx <- reg$indices[[dom_key]]
  cands <- idx$candidates

  # Explicit ns argument
  if (has_ns) {
    hit_i <- idx$by_qname[[paste0("{", target_ns, "}", pq$local)]]
    if (is.null(hit_i) && target_ns %in% names(reg$namespaces)) {
      mapped_ns <- unname(reg$namespaces[[target_ns]])
      hit_i <- idx$by_qname[[paste0("{", mapped_ns, "}", pq$local)]]
    }
    if (!is.null(hit_i)) {
      return(cands[[hit_i]])
    }
    if (error_on_missing) {
      soap_abort_missing_type(
        name,
        cands,
        reg = reg,
        target_ns = target_ns,
        local_name = pq$local,
        call_hint = call_hint,
        call = call
      )
    }
    return(NULL)
  }

  # Expanded QName: {ns}local
  if (isTRUE(pq$is_expanded)) {
    hit_i <- idx$by_qname[[paste0("{", pq$ns, "}", pq$local)]]
    if (!is.null(hit_i)) {
      return(cands[[hit_i]])
    }
    if (error_on_missing) {
      soap_abort_missing_type(
        name,
        cands,
        reg = reg,
        local_name = pq$local,
        call_hint = call_hint,
        call = call
      )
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
    if (length(prefix_uris) == 1L) {
      hit_i <- idx$by_qname[[paste0("{", prefix_uris[[1L]], "}", pq$local)]]
      if (!is.null(hit_i)) {
        return(cands[[hit_i]])
      }
      if (error_on_missing) {
        soap_abort_missing_type(
          name,
          cands,
          reg = reg,
          local_name = pq$local,
          call_hint = call_hint,
          call = call
        )
      }
      return(NULL)
    }
    if (length(prefix_uris) > 1L) {
      matched_idxs <- integer(0)
      for (uri in prefix_uris) {
        hit_i <- idx$by_qname[[paste0("{", uri, "}", pq$local)]]
        if (!is.null(hit_i)) {
          matched_idxs <- c(matched_idxs, hit_i)
        }
      }
      if (length(matched_idxs) == 1L) {
        return(cands[[matched_idxs[[1L]]]])
      }
      if (length(matched_idxs) > 1L) {
        if (error_on_ambiguous) {
          loc_idxs <- idx$by_local[[pq$local]]
          matches <- Filter(
            function(c) !is.null(c$ns) && c$ns %in% prefix_uris,
            cands[loc_idxs]
          )
          soap_abort_ambiguous_type(pq$local, matches, reg, call_hint = call_hint, call = call)
        }
        return(NULL)
      }
      if (error_on_missing) {
        soap_abort_missing_type(
          name,
          cands,
          reg = reg,
          local_name = pq$local,
          call_hint = call_hint,
          call = call
        )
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
      soap_abort_missing_type(
        name,
        cands,
        reg = reg,
        local_name = pq$local,
        unknown_prefix = pq$prefix,
        call_hint = call_hint,
        call = call
      )
    }
    return(NULL)
  }

  # Bare local name
  hit_i <- idx$unique_local[[pq$local]]
  if (!is.null(hit_i)) {
    return(cands[[hit_i]])
  }

  loc_idxs <- idx$by_local[[pq$local]]
  if (length(loc_idxs) == 0L) {
    if (error_on_missing) {
      soap_abort_missing_type(
        name,
        cands,
        reg = reg,
        local_name = pq$local,
        call_hint = call_hint,
        call = call
      )
    }
    return(NULL)
  }

  if (error_on_ambiguous) {
    soap_abort_ambiguous_type(pq$local, cands[loc_idxs], reg, call_hint = call_hint, call = call)
  }
  NULL
}

soap_abort_ambiguous_type <- function(
  local_name,
  matches,
  registry = NULL,
  call_hint = NULL,
  call = parent.frame()
) {
  seen_qnames <- character(0)
  seen_ns <- character(0)
  lines <- character(0)
  examples <- character(0)
  fn_label <- if (soap_is_nonempty_scalar(call_hint)) call_hint else "factory$create"

  for (m in matches) {
    qn <- soap_format_qname(m$local, m$ns)
    if (qn %in% seen_qnames) {
      next
    }
    seen_qnames <- c(seen_qnames, qn)
    if (soap_is_nonempty_scalar(m$ns)) {
      seen_ns <- unique(c(seen_ns, m$ns))
    }
    lines <- c(lines, soap_named_chr(sprintf("%s (%s)", qn, m$kind), "*"))
    if (soap_is_nonempty_scalar(m$ns) && length(examples) < 6L) {
      examples <- c(
        examples,
        soap_named_chr(sprintf('`%s("%s", ns = "%s")`', fn_label, m$local, m$ns), "i"),
        soap_named_chr(sprintf('`%s("%s")`', fn_label, qn), "i")
      )
      pfx <- soap_preferred_ns_prefix(m$ns, registry)
      if (soap_is_nonempty_scalar(pfx)) {
        examples <- c(
          examples,
          soap_named_chr(sprintf('`%s("%s:%s")`', fn_label, pfx, m$local), "i")
        )
      }
    }
  }

  msg_vec <- soap_escape_cli_braces(c(
    sprintf("Type '%s' is ambiguous across %d namespaces.", local_name, length(seen_qnames)),
    lines,
    examples[!duplicated(examples)]
  ))
  soap_abort_type(
    msg_vec,
    type_name = local_name,
    namespaces = seen_ns,
    call = call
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
      s <- soap_trim_ws(s)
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
      s <- soap_trim_ws(s)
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
  non_na_input <- !is.na(val) & nzchar(soap_trim_ws(as.character(val)))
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
    "integer" = soap_parse_nonneg_integer(val),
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
        val_chr <- tolower(soap_trim_ws(as.character(val)))
        res <- rep(NA, length(val_chr))
        res[!is.na(val) & (val_chr == "true" | val_chr == "1")] <- TRUE
        res[!is.na(val) & (val_chr == "false" | val_chr == "0")] <- FALSE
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
