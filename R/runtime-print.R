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
