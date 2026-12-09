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
  op_key <- soap_first_nonempty(op_def$input_element_qname, input_elem)
  op_type <- soap_lookup_op_element_type(schema, op_key, fallback_name = input_elem)
  reg <- soap_as_registry(schema)
  cands <- soap_collect_candidates(reg)
  loc_counts <- if (length(cands) > 0L) table(vapply(cands, `[[`, character(1), "local")) else table(character(0))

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
        if (
          soap_is_nonempty_scalar(elem$type_qname) &&
            soap_is_nonempty_scalar(elem$type_ns) &&
            !identical(elem$type_ns, soap_xsd_ns_uri()) &&
            elem$type %in% names(loc_counts) &&
            loc_counts[[elem$type]] > 1L
        ) {
          elem$type_qname
        } else {
          elem$type
        }
      } else {
        "any"
      }
      if (soap_max_occurs_is_repeated(elem$maxOccurs)) {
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

soap_format_op_signature <- function(op_name, op_def, schema, nbsp = FALSE) {
  args_info <- soap_format_operation_args(op_name, op_def, schema)
  if (length(args_info) == 0L) {
    return(sprintf("%s()", op_name))
  }
  sep <- if (isTRUE(nbsp)) ":\u00a0" else ": "
  parts <- vapply(
    args_info,
    function(a) paste0(a$name, sep, a$type),
    character(1),
    USE.NAMES = FALSE
  )
  sprintf("%s(%s)", op_name, paste(parts, collapse = ", "))
}

soap_wrap_line <- function(line, avail, eff_exdent) {
  if (is.na(line)) {
    return(character(0))
  }
  too_wide <- function(lines) isTRUE(any(cli::ansi_nchar(lines) > avail))

  wrapped <- as.character(cli::ansi_strwrap(line, width = avail, exdent = eff_exdent))
  if (!too_wide(wrapped)) {
    return(wrapped)
  }

  line_sp <- gsub("\u00a0", " ", line, fixed = TRUE)
  wrapped_sp <- as.character(cli::ansi_strwrap(line_sp, width = avail, exdent = eff_exdent))
  sig_alone <- length(wrapped_sp) >= 2L &&
    grepl("^Signature:$", trimws(cli::ansi_strip(wrapped_sp[[1L]])))
  if (!too_wide(wrapped_sp) && !sig_alone) {
    return(wrapped_sp)
  }

  # soap_cli_row() closes dim ANSI styling on `label` before `value`, so splitting at `(` preserves styling.
  m <- regexpr("[[:alnum:]_][(]", line)
  if (m[[1L]] < 1L) {
    return(wrapped_sp)
  }
  split_pos <- m[[1L]] + 1L
  tail_part <- substr(line, split_pos + 1L, nchar(line))
  if (!nzchar(tail_part) || identical(tail_part, ")")) {
    return(wrapped_sp)
  }

  head_part <- substr(line, 1L, split_pos)
  head_wrapped <- as.character(
    cli::ansi_strwrap(head_part, width = max(avail, cli::ansi_nchar(head_part) + 1L))
  )
  cont_exdent <- min(eff_exdent + 2L, max(0L, avail - 10L))
  tail_wrapped <- as.character(
    cli::ansi_strwrap(tail_part, width = avail, indent = cont_exdent, exdent = cont_exdent)
  )
  if (too_wide(tail_wrapped)) {
    tail_sp <- gsub("\u00a0", " ", tail_part, fixed = TRUE)
    tail_wrapped <- as.character(
      cli::ansi_strwrap(tail_sp, width = avail, indent = cont_exdent, exdent = cont_exdent)
    )
  }
  c(head_wrapped, tail_wrapped)
}

soap_cli_wrap <- function(text, indent = 0L, exdent = 0L) {
  if (length(text) == 0L) {
    return(character(0))
  }
  avail <- max(20L, cli::console_width() - as.integer(indent))
  eff_exdent <- min(as.integer(exdent), max(0L, avail - 10L))
  prefix <- strrep(" ", as.integer(indent))
  out <- character(0)
  for (line in text) {
    wrapped <- soap_wrap_line(line, avail = avail, eff_exdent = eff_exdent)
    wrapped <- gsub("\u00a0", " ", wrapped, fixed = TRUE)
    out <- c(out, paste0(prefix, wrapped))
  }
  out
}

soap_cli_row_wrap <- function(label, value, suffix = "", indent = 2L) {
  soap_cli_wrap(
    soap_cli_row(label, value, suffix = suffix),
    indent = indent,
    exdent = cli::ansi_nchar(gsub(" +", " ", label))
  )
}

soap_cli_sub_bullets <- function(items) {
  d <- cli::cli_div(theme = list(".soap_sub" = list("margin-left" = 2, "margin-top" = 0, "margin-bottom" = 0)))
  cli::cli_par(class = "soap_sub")
  cli::cli_bullets(soap_escape_cli_braces(soap_named_chr(items, " ")))
  cli::cli_end()
  cli::cli_end(d)
}

soap_cli_row <- function(label, value, suffix = "") {
  paste0(cli::style_dim(label), value, suffix)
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

  lines <- cli::style_bold(title)
  if (!is.null(service_name) && length(service_name) == 1L && !is.na(service_name) && nzchar(service_name)) {
    lines <- c(lines, soap_cli_row_wrap("Service:    ", service_name))
  }
  if (!is.null(port_name) && length(port_name) == 1L && !is.na(port_name) && nzchar(port_name)) {
    lines <- c(lines, soap_cli_row_wrap("Port:       ", sprintf("%s (SOAP %s)", port_name, ver)))
  } else {
    lines <- c(lines, soap_cli_row_wrap("SOAP:       ", ver))
  }
  lines <- c(
    lines,
    soap_cli_row_wrap("Endpoint:   ", ep),
    soap_cli_row_wrap("Headers:    ", sprintf("%d attached", as.integer(headers_count)))
  )

  op_names <- if (!is.null(operations)) names(operations) else character(0)
  n_ops <- length(op_names)
  lines <- c(lines, soap_cli_wrap(cli::style_dim(sprintf("Operations (%d):", n_ops)), indent = 2L))

  if (n_ops == 0L) {
    lines <- c(lines, soap_cli_wrap(cli::style_dim("(none)"), indent = 4L))
  } else {
    shown <- op_names[seq_len(min(n_ops, max_ops))]
    op_items <- vapply(
      shown,
      function(nm) {
        op_def <- operations[[nm]]
        display_nm <- if (!is.null(op_def$r_name) && nzchar(op_def$r_name)) op_def$r_name else nm
        sprintf("-\u00a0%s", soap_format_op_signature(display_nm, op_def, schema, nbsp = TRUE))
      },
      character(1),
      USE.NAMES = FALSE
    )
    lines <- c(lines, soap_cli_wrap(op_items, indent = 4L, exdent = 2L))
    if (n_ops > max_ops) {
      lines <- c(
        lines,
        soap_cli_wrap(
          cli::style_dim(sprintf("... and %d more (use $describe_operation(name) to inspect)", n_ops - max_ops)),
          indent = 4L
        )
      )
    }
  }
  cli::cat_line(lines)
  invisible(NULL)
}

soap_describe_operation <- function(op_name, op_def, schema, call = parent.frame()) {
  if (!soap_is_nonempty_scalar(op_name)) {
    soap_abort_type("Operation name must be a non-empty character string.", type_name = NULL, call = call)
  }
  if (is.null(op_def)) {
    soap_abort_type(
      soap_escape_cli_braces(sprintf("Operation '%s' not found.", op_name)),
      type_name = op_name,
      call = call
    )
  }
  sig_nbsp <- soap_format_op_signature(op_name, op_def, schema, nbsp = TRUE)
  sig <- gsub("\u00a0", " ", sig_nbsp, fixed = TRUE)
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

  lines <- c(
    cli::style_bold(sprintf("<Operation: %s>", op_name)),
    soap_cli_row_wrap("Signature:  ", sig_nbsp),
    soap_cli_row_wrap("SOAPAction: ", action_str)
  )
  if (!is.null(op_def$input_message) && length(op_def$input_message) == 1L && !is.na(op_def$input_message)) {
    lines <- c(lines, soap_cli_row_wrap("Input:      ", op_def$input_message))
  }
  if (!is.null(op_def$output_message) && length(op_def$output_message) == 1L && !is.na(op_def$output_message)) {
    out_elem <- soap_first_nonempty(op_def$output_element_qname, op_def$output_element)
    out_val <- if (soap_is_nonempty_scalar(out_elem)) {
      sprintf("%s (%s)", op_def$output_message, out_elem)
    } else {
      op_def$output_message
    }
    lines <- c(lines, soap_cli_row_wrap("Output:     ", out_val))
  }
  if (
    !is.null(op_def$documentation) &&
      length(op_def$documentation) == 1L &&
      !is.na(op_def$documentation) &&
      nzchar(trimws(op_def$documentation))
  ) {
    lines <- c(lines, soap_cli_row_wrap("Docs:       ", trimws(op_def$documentation)))
  }
  if (length(args_info) > 0L) {
    lines <- c(lines, soap_cli_wrap(cli::style_dim("Arguments:"), indent = 2L))
    arg_items <- vapply(
      args_info,
      function(a) sprintf("-\u00a0%s:\u00a0%s", a$name, a$type),
      character(1),
      USE.NAMES = FALSE
    )
    lines <- c(lines, soap_cli_wrap(arg_items, indent = 4L, exdent = 2L))
  }

  cli::cat_line(lines)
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

soap_print_factory_summary <- function(
  schema,
  title = "<Factory>",
  max_per_kind = 10L,
  constructor_map = NULL
) {
  reg <- soap_as_registry(schema)
  cands <- soap_collect_candidates(reg, prefer_elements = FALSE)
  seen <- character(0)
  entries <- list()
  for (c in cands) {
    if (!c$key %in% seen) {
      seen <- c(seen, c$key)
      entries[[length(entries) + 1L]] <- c
    }
  }

  n_entries <- length(entries)
  kinds <- if (n_entries > 0L) {
    vapply(entries, function(e) soap_first_nonempty(e$kind, "unknown"), character(1))
  } else {
    character(0)
  }
  loc_names <- if (n_entries > 0L) {
    vapply(entries, function(e) e$local, character(1))
  } else {
    character(0)
  }
  loc_counts <- if (n_entries > 0L) table(loc_names) else table(character(0))
  ns_map <- soap_list_namespaces(reg)

  format_label <- function(e) {
    ctor <- if (!is.null(constructor_map) && e$key %in% names(constructor_map)) {
      constructor_map[[e$key]]
    } else {
      NULL
    }
    if (loc_counts[[e$local]] > 1L) {
      qn <- soap_format_qname(e$local, e$ns)
      if (soap_is_nonempty_scalar(ctor) && !identical(ctor, e$local)) {
        sprintf("%s (%s)", ctor, qn)
      } else {
        qn
      }
    } else {
      e$local
    }
  }

  labels <- if (n_entries > 0L) vapply(entries, format_label, character(1)) else character(0)
  complex_names <- labels[kinds == "complex"]
  simple_names <- labels[kinds == "simple"]
  element_names <- labels[kinds == "element"]

  rows <- character(0)
  if (length(ns_map) == 1L) {
    rows <- c(rows, soap_cli_row("Namespace: ", unname(ns_map[1L])))
  } else if (length(ns_map) > 1L) {
    ns_pfxs <- names(ns_map)
    ns_labels <- vapply(
      seq_along(ns_map),
      function(i) {
        pfx <- if (!is.null(ns_pfxs)) ns_pfxs[[i]] else ""
        uri <- unname(ns_map[[i]])
        if (nzchar(pfx)) sprintf("%s=%s", pfx, uri) else uri
      },
      character(1),
      USE.NAMES = FALSE
    )
    rows <- c(
      rows,
      soap_cli_row(sprintf("Namespaces (%d): ", length(ns_map)), paste(ns_labels, collapse = ", "))
    )
  }
  rows <- c(
    rows,
    soap_cli_row(
      "Types: ",
      sprintf(
        "%d (%d complex, %d simple, %d element)",
        n_entries,
        length(complex_names),
        length(simple_names),
        length(element_names)
      )
    )
  )

  fmt_cat <- function(label, nms) {
    if (length(nms) == 0L) {
      return(NULL)
    }
    shown <- nms[seq_len(min(length(nms), max_per_kind))]
    suffix <- if (length(nms) > max_per_kind) {
      cli::style_dim(sprintf(", ... (+%d more)", length(nms) - max_per_kind))
    } else {
      ""
    }
    soap_cli_row(sprintf("%-9s", paste0(label, ":")), paste(shown, collapse = ", "), suffix = suffix)
  }

  rows <- c(
    rows,
    fmt_cat("Complex", complex_names),
    fmt_cat("Simple", simple_names),
    fmt_cat("Element", element_names)
  )

  cli::cat_line(cli::cli_fmt({
    cli::cli_text(cli::style_bold(soap_escape_cli_braces(title)))
    cli::cli_bullets(soap_escape_cli_braces(soap_named_chr(rows, " ")))
  }))
  invisible(NULL)
}

soap_describe_type <- function(type_name, schema, ns = NULL, constructor_map = NULL, call = parent.frame()) {
  if (!soap_is_nonempty_scalar(type_name)) {
    soap_abort_type("Type name must be a non-empty character string.", type_name = NULL, call = call)
  }
  if (is.null(schema)) {
    soap_abort_type(
      soap_escape_cli_braces(sprintf("Type '%s' not found.", type_name)),
      type_name = type_name,
      call = call
    )
  }

  target_name <- type_name
  target_ns <- ns
  if (!is.null(constructor_map) && is.null(target_ns) && soap_is_nonempty_scalar(target_name)) {
    matched_idx <- which(as.character(constructor_map) == as.character(target_name))
    if (length(matched_idx) == 1L) {
      target_name <- names(constructor_map)[[matched_idx]]
    }
  }

  cand <- soap_resolve_candidate(
    target_name,
    ns = target_ns,
    schema = schema,
    domain = "types_first",
    error_on_missing = TRUE,
    error_on_ambiguous = TRUE,
    call_hint = "describe_type",
    call = call
  )
  td <- cand$def
  kind <- if (!is.null(td$kind) && length(td$kind) == 1L && !is.na(td$kind)) td$kind else "unknown"

  lines <- cli::style_bold(sprintf("<Type: %s (%s)>", cand$local, kind))
  if (soap_is_nonempty_scalar(cand$ns)) {
    lines <- c(lines, soap_cli_row_wrap("Namespace: ", cand$ns))
  }
  if (!is.null(constructor_map) && cand$key %in% names(constructor_map)) {
    ctor <- constructor_map[[cand$key]]
    if (soap_is_nonempty_scalar(ctor) && !identical(ctor, cand$local)) {
      lines <- c(lines, soap_cli_row_wrap("Constructor: ", sprintf("%s()", ctor)))
    }
  }
  if (!is.null(td$base) && length(td$base) == 1L && !is.na(td$base) && nzchar(td$base)) {
    base_str <- if (
      soap_is_nonempty_scalar(td$base_qname) &&
        soap_is_nonempty_scalar(td$base_ns) &&
        !identical(td$base_ns, soap_xsd_ns_uri()) &&
        !identical(td$base_ns, cand$ns)
    ) {
      td$base_qname
    } else {
      td$base
    }
    lines <- c(lines, soap_cli_row_wrap("Base: ", base_str))
  }
  if (!is.null(td$type) && length(td$type) == 1L && !is.na(td$type) && nzchar(td$type)) {
    type_str <- if (
      soap_is_nonempty_scalar(td$type_qname) &&
        soap_is_nonempty_scalar(td$type_ns) &&
        !identical(td$type_ns, soap_xsd_ns_uri()) &&
        !identical(td$type_ns, cand$ns)
    ) {
      td$type_qname
    } else {
      td$type
    }
    lines <- c(lines, soap_cli_row_wrap("Type: ", type_str))
  }
  if (!is.null(td$values) && length(td$values) > 0L) {
    lines <- c(lines, soap_cli_row_wrap("Values: ", paste(td$values, collapse = ", ")))
  }

  if (!is.null(td$attributes) && length(td$attributes) > 0L) {
    attr_items <- character(0)
    for (anm in names(td$attributes)) {
      at_def <- td$attributes[[anm]]
      at <- at_def$type
      at_str <- if (!is.null(at) && length(at) == 1L && !is.na(at)) {
        if (
          soap_is_nonempty_scalar(at_def$type_qname) &&
            soap_is_nonempty_scalar(at_def$type_ns) &&
            !identical(at_def$type_ns, soap_xsd_ns_uri()) &&
            !identical(at_def$type_ns, cand$ns)
        ) {
          at_def$type_qname
        } else {
          at
        }
      } else {
        "any"
      }
      attr_items <- c(attr_items, sprintf("-\u00a0@%s:\u00a0%s", anm, at_str))
    }
    lines <- c(lines, soap_cli_wrap(cli::style_dim("Attributes:"), indent = 2L))
    lines <- c(lines, soap_cli_wrap(attr_items, indent = 4L, exdent = 2L))
  }

  if (!is.null(td$elements) && length(td$elements) > 0L) {
    elem_items <- character(0)
    for (enm in names(td$elements)) {
      el <- td$elements[[enm]]
      et <- el$type
      et_str <- if (!is.null(et) && length(et) == 1L && !is.na(et)) {
        if (
          soap_is_nonempty_scalar(el$type_qname) &&
            soap_is_nonempty_scalar(el$type_ns) &&
            !identical(el$type_ns, soap_xsd_ns_uri()) &&
            !identical(el$type_ns, cand$ns)
        ) {
          el$type_qname
        } else {
          et
        }
      } else {
        "any"
      }
      occ <- if (soap_max_occurs_is_repeated(el$maxOccurs)) {
        if (identical(trimws(as.character(el$maxOccurs)), "unbounded")) {
          " [unbounded]"
        } else {
          sprintf(" [max %s]", trimws(as.character(el$maxOccurs)))
        }
      } else {
        ""
      }
      elem_items <- c(elem_items, sprintf("-\u00a0%s:\u00a0%s%s", enm, et_str, occ))
    }
    lines <- c(lines, soap_cli_wrap(cli::style_dim("Elements:"), indent = 2L))
    lines <- c(lines, soap_cli_wrap(elem_items, indent = 4L, exdent = 2L))
  }

  cli::cat_line(lines)
  invisible(td)
}

soap_format_object_value <- function(val, max_len = 60L) {
  if (is.null(val)) {
    return("NULL")
  }
  if (inherits(val, "soap_nil")) {
    return("<soap_nil>")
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
    return(paste(format(val, "%Y-%m-%d %H:%M:%S", usetz = TRUE), collapse = ", "))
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
  soap_ns <- attr(x, "soap_ns")
  type_label <- if (!is.null(soap_type) && length(soap_type) == 1L && !is.na(soap_type) && nzchar(soap_type)) {
    soap_type
  } else {
    "unknown"
  }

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

  cli::cat_line(cli::cli_fmt({
    cli::cli_text(cli::style_bold(soap_escape_cli_braces(sprintf("<soap_object: %s>", type_label))))
    if (soap_is_nonempty_scalar(soap_ns)) {
      cli::cli_bullets(soap_escape_cli_braces(soap_named_chr(soap_cli_row("Namespace: ", soap_ns), " ")))
    }
    if (length(attr_names) > 0L) {
      cli::cli_bullets(soap_named_chr(cli::style_dim("Attributes:"), " "))
      attr_items <- vapply(
        attr_names,
        function(anm) sprintf("@%s: %s", anm, soap_format_object_value(x[[anm]])),
        character(1),
        USE.NAMES = FALSE
      )
      soap_cli_sub_bullets(attr_items)
    }
    if (length(field_names) > 0L) {
      cli::cli_bullets(soap_named_chr(cli::style_dim("Fields:"), " "))
      field_items <- vapply(
        field_names,
        function(fnm) sprintf("%s: %s", fnm, soap_format_object_value(x[[fnm]])),
        character(1),
        USE.NAMES = FALSE
      )
      soap_cli_sub_bullets(field_items)
    }
    if (length(attr_names) == 0L && length(field_names) == 0L) {
      cli::cli_bullets(soap_named_chr(cli::style_dim("(empty)"), " "))
    }
  }))
  invisible(x)
}

soap_print_value <- function(x) {
  soap_type <- attr(x, "soap_type")
  soap_ns <- attr(x, "soap_ns")
  type_label <- if (!is.null(soap_type) && length(soap_type) == 1L && !is.na(soap_type) && nzchar(soap_type)) {
    soap_type
  } else {
    "unknown"
  }

  raw_val <- x
  rem_cls <- setdiff(oldClass(raw_val), "soap_value")
  class(raw_val) <- if (length(rem_cls) > 0L) rem_cls else NULL
  attr(raw_val, "soap_type") <- NULL
  attr(raw_val, "soap_ns") <- NULL
  val_txt <- soap_format_object_value(raw_val)

  cli::cat_line(cli::cli_fmt({
    header <- paste(
      cli::style_bold(soap_escape_cli_braces(sprintf("<soap_value: %s>", type_label))),
      soap_escape_cli_braces(val_txt)
    )
    cli::cli_text(header)
    if (soap_is_nonempty_scalar(soap_ns)) {
      cli::cli_bullets(soap_escape_cli_braces(soap_named_chr(soap_cli_row("Namespace: ", soap_ns), " ")))
    }
  }))
  invisible(x)
}
