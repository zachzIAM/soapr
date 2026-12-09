gen_resolve_input_element <- function(op_def, fallback_name) {
  if (
    !is.null(op_def$input_element) &&
      length(op_def$input_element) == 1L &&
      !is.na(op_def$input_element) &&
      nzchar(op_def$input_element)
  ) {
    op_def$input_element
  } else {
    fallback_name
  }
}

gen_collect_all_operations <- function(wsdl) {
  all_ops <- list()
  conflicts <- character(0)
  for (svc in wsdl$get_services()) {
    for (port in svc$ports) {
      ops <- wsdl$get_operations(port$binding)
      for (op_name in names(ops)) {
        if (is.null(all_ops[[op_name]])) {
          all_ops[[op_name]] <- ops[[op_name]]
        } else {
          existing <- all_ops[[op_name]]
          cand <- ops[[op_name]]
          existing_in <- soap_first_nonempty(existing$input_element_qname, existing$input_element) %||%
            existing$input_message %||% ""
          cand_in <- soap_first_nonempty(cand$input_element_qname, cand$input_element) %||%
            cand$input_message %||% ""
          if (!identical(existing_in, cand_in)) {
            conflicts <- c(conflicts, op_name)
          }
        }
      }
    }
  }
  if (length(conflicts) > 0L) {
    conflicts <- unique(conflicts)
    cli::cli_warn(soap_escape_cli_braces(sprintf(
      "Operation(s) %s have conflicting definitions across ports; keeping the first binding.",
      paste(sprintf("'%s'", conflicts), collapse = ", ")
    )))
  }
  all_ops
}

gen_process_operation_args <- function(op_name, op_def, types) {
  type_name <- gen_resolve_input_element(op_def, op_name)
  op_key <- soap_first_nonempty(op_def$input_element_qname, type_name)
  op_type <- soap_lookup_op_element_type(types, op_key, fallback_name = type_name)

  if (!is.null(op_type) && op_type$kind == "complex") {
    validations <- c()

    process_arg <- function(elem_name, elem_def) {
      type_key <- soap_first_nonempty(elem_def$type_qname, elem_def$type)
      type_cand <- soap_resolve_candidate(type_key, schema = types, domain = "types_first")
      type_def <- if (!is.null(type_cand)) type_cand$def else NULL
      expected_type_key <- if (!is.null(type_cand)) type_cand$key else type_key

      is_enum <- FALSE
      is_complex <- FALSE
      choices_vec <- ""

      if (
        !is.null(type_def) &&
          type_def$kind == "simple" &&
          !is.null(type_def$values) &&
          length(type_def$values) > 0
      ) {
        is_enum <- TRUE
        vals_str <- paste(
          sprintf('"%s"', gen_escape_r_string(type_def$values)),
          collapse = ", "
        )
        choices_vec <- sprintf("c(%s)", vals_str)
      } else if (!is.null(type_def) && type_def$kind == "complex") {
        is_complex <- TRUE
      }

      # Keep omitted minOccurs optional in generated R function signatures for backwards compatibility;
      # only explicit minOccurs > 0 omits the `= NA` default.
      is_optional <- TRUE
      if (!is.null(elem_def$minOccurs) && !is.na(elem_def$minOccurs)) {
        min_occ <- suppressWarnings(as.integer(elem_def$minOccurs))
        if (length(min_occ) == 1L && !is.na(min_occ) && min_occ > 0L) {
          is_optional <- FALSE
        }
      }

      default_val <- if (is_optional) "NA" else ""
      r_elem <- gen_quote_r_ident(elem_name)

      arg_str <- if (default_val != "") paste0(r_elem, " = ", default_val) else r_elem

      if (is_enum) {
        validations <<- c(
          validations,
          sprintf(
            'soap_validate_enum(%s, %s, "%s")',
            r_elem,
            choices_vec,
            gen_escape_r_string(elem_name)
          )
        )
      } else if (is_complex) {
        is_rep <- soap_max_occurs_is_repeated(elem_def$maxOccurs)
        val_call <- if (is_rep) {
          sprintf(
            'check_soap_type(%s, "%s", "%s", is_repeated = TRUE)',
            r_elem,
            gen_escape_r_string(expected_type_key),
            gen_escape_r_string(elem_name)
          )
        } else {
          sprintf(
            'check_soap_type(%s, "%s", "%s")',
            r_elem,
            gen_escape_r_string(expected_type_key),
            gen_escape_r_string(elem_name)
          )
        }
        validations <<- c(validations, val_call)
      }

      p_doc <- gen_sanitize_roxygen_text(elem_def$documentation %||% paste(elem_name))

      list(
        str = arg_str,
        name = elem_name,
        doc = paste0(elem_name, " ", p_doc),
        assignment = sprintf(".soapr_args[['%s']] <- %s", gen_escape_r_string(elem_name), r_elem)
      )
    }

    arg_objs <- purrr::imap(op_type$elements, function(e, n) {
      process_arg(n, e)
    })

    args_str <- paste(purrr::map_chr(arg_objs, "str"), collapse = ", ")
    param_docs <- unname(purrr::map_chr(arg_objs, "doc"))
    param_docs_str <- if (length(param_docs) > 0) {
      paste(sprintf("#' @param %s", param_docs), collapse = "\n    ")
    } else {
      ""
    }
    arg_assignments <- unname(purrr::map_chr(arg_objs, "assignment"))

    return(list(
      args = args_str,
      args_init = "list()",
      param_docs = param_docs,
      param_docs_str = param_docs_str,
      validation_code = if (length(validations) > 0) {
        paste(validations, collapse = "\n      ")
      } else {
        NULL
      },
      arg_assignments = arg_assignments,
      arg_validations = unname(validations)
    ))
  }

  if (!is.null(op_type) && op_type$kind == "element") {
    arg_name <- op_type$name
    r_arg_name <- gen_quote_r_ident(arg_name)
    doc_text <- gen_sanitize_roxygen_text(op_type$documentation %||% paste(arg_name))
    param_doc <- sprintf("%s %s", arg_name, doc_text)

    return(list(
      args = sprintf("%s = NA", r_arg_name),
      args_init = "list()",
      param_docs = param_doc,
      param_docs_str = sprintf("#' @param %s", param_doc),
      validation_code = NULL,
      arg_assignments = sprintf(".soapr_args[['%s']] <- %s", gen_escape_r_string(arg_name), r_arg_name),
      arg_validations = NULL
    ))
  }

  list(
    args = "...",
    args_init = "list(...)",
    param_docs = "... Additional arguments.",
    param_docs_str = "#' @param ... Additional arguments.",
    validation_code = NULL,
    arg_assignments = NULL,
    arg_validations = NULL
  )
}

gen_client_reserved_names <- function() {
  c(
    "url", "port_def", "types", "transport", "headers", "verbose",
    "config", "persist_cookies", "cookie_file", "service_name", "port_name",
    "last_request", "last_response",
    "initialize", "add_header", "clear_headers", "clear_cookies",
    "print", "describe_operation", "call",
    "owns_cookie_file", "finalize", "call_operation",
    "clone", ".__enclos_env__"
  )
}

gen_rd_reserved_names <- function() {
  c("Client", "TypeFactory", "new_client", "get_schema", "soap_nil", "print.soap_object", "print.soap_value")
}

gen_resolve_op_method_names <- function(op_names, warn = FALSE) {
  reserved <- gen_client_reserved_names()
  used <- reserved
  mapped <- stats::setNames(character(length(op_names)), op_names)
  renames <- character(0)
  for (nm in op_names) {
    if (nm %in% used) {
      cand <- gen_disambiguate_member_name(nm, used, suffix = "_op")
      mapped[[nm]] <- cand
      renames[[nm]] <- cand
      used <- c(used, cand)
    } else {
      mapped[[nm]] <- nm
      used <- c(used, nm)
    }
  }
  if (isTRUE(warn) && length(renames) > 0L) {
    pairs <- paste(sprintf("'%s' -> '%s'", names(renames), unname(renames)), collapse = ", ")
    cli::cli_warn(soap_escape_cli_braces(sprintf(
      "Renamed Client operation method(s) colliding with R6 members: %s.",
      pairs
    )))
  }
  mapped
}

gen_detached_docs_vm <- function(wsdl) {
  all_ops <- gen_collect_all_operations(wsdl)
  types <- wsdl$get_type_definitions()
  method_map <- gen_resolve_op_method_names(names(all_ops), warn = FALSE)
  used_aliases <- gen_rd_reserved_names()

  op_list <- purrr::imap(all_ops, function(op, name) {
    method_name <- method_map[[name]]
    doc <- gen_sanitize_roxygen_text(op$documentation %||% paste("Calling operation", name))
    if (!identical(method_name, name)) {
      doc <- sprintf("%s (WSDL operation: %s)", doc, name)
    }
    args_info <- gen_process_operation_args(name, op, types)
    usage_doc <- paste0(gen_quote_r_ident(method_name), "(", args_info$args, ")")

    alias_name <- if (name %in% used_aliases) {
      gen_disambiguate_member_name(name, used_aliases, suffix = "_op")
    } else {
      name
    }
    used_aliases <<- c(used_aliases, alias_name)

    list(
      name = name,
      title = doc,
      usage_doc = usage_doc,
      param_docs = args_info$param_docs,
      alias = alias_name
    )
  })

  list(detached_docs = purrr::set_names(op_list, NULL))
}

gen_build_client_view_model <- function(wsdl) {
  all_ops <- gen_collect_all_operations(wsdl)
  types <- wsdl$get_type_definitions()
  tns <- wsdl$get_target_namespace()
  method_map <- gen_resolve_op_method_names(names(all_ops), warn = TRUE)

  op_list <- purrr::imap(all_ops, function(op, name) {
    method_name <- method_map[[name]]
    doc <- gen_sanitize_roxygen_text(
      op$documentation %||% paste("Call operation", name),
      multiline = TRUE
    )
    if (!identical(method_name, name)) {
      doc <- paste0(doc, " (WSDL operation: ", name, ")")
    }
    input_element <- gen_resolve_input_element(op, name)
    args_info <- gen_process_operation_args(name, op, types)

    list(
      name = gen_escape_r_string(name),
      r_name = gen_quote_r_ident(method_name),
      input_element = gen_escape_r_string(input_element),
      doc = doc,
      args = args_info$args,
      args_init = args_info$args_init,
      param_docs_str = args_info$param_docs_str,
      arg_assignments = args_info$arg_assignments,
      arg_validations = args_info$arg_validations
    )
  })

  op_list <- purrr::set_names(op_list, NULL)
  if (length(op_list) > 0) {
    op_list[[length(op_list)]]$last <- TRUE
  }

  list(
    operations = op_list,
    has_operations = length(op_list) > 0L,
    tns = gen_escape_r_string(tns)
  )
}
