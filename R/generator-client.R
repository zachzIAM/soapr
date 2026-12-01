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
  for (svc in wsdl$get_services()) {
    for (port in svc$ports) {
      ops <- wsdl$get_operations(port$binding)
      for (op_name in names(ops)) {
        if (is.null(all_ops[[op_name]])) {
          all_ops[[op_name]] <- ops[[op_name]]
        }
      }
    }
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

      is_optional <- TRUE
      if (
        !is.null(elem_def$use) &&
          !is.na(elem_def$use) &&
          elem_def$use == "required"
      ) {
        is_optional <- FALSE
      }
      if (
        !is.null(elem_def$minOccurs) &&
          !is.na(elem_def$minOccurs) &&
          as.integer(elem_def$minOccurs) > 0
      ) {
        is_optional <- FALSE
      }

      default_val <- if (is_optional) "NA" else ""
      r_elem <- gen_quote_r_ident(elem_name)

      arg_str <- if (default_val != "") paste0(r_elem, " = ", default_val) else r_elem

      if (is_enum) {
        is_nillable <- isTRUE(elem_def$nillable)
        if (is_optional || is_nillable) {
          validations <<- c(
            validations,
            sprintf(
              paste0(
                "if (!is.null(%s) && !soap_is_nil(%s) && ",
                "!(is.atomic(%s) && length(%s) == 1L && is.na(%s))) %s <- match.arg(%s, %s)"
              ),
              r_elem,
              r_elem,
              r_elem,
              r_elem,
              r_elem,
              r_elem,
              r_elem,
              choices_vec
            )
          )
        } else {
          validations <<- c(
            validations,
            sprintf("%s <- match.arg(%s, %s)", r_elem, r_elem, choices_vec)
          )
        }
      } else if (is_complex) {
        validations <<- c(
          validations,
          sprintf(
            'check_soap_type(%s, "%s", "%s")',
            r_elem,
            gen_escape_r_string(expected_type_key),
            gen_escape_r_string(elem_name)
          )
        )
      }

      p_doc <- elem_def$documentation %||% paste(elem_name)

      list(
        str = arg_str,
        name = elem_name,
        doc = paste0(elem_name, " ", p_doc),
        assignment = sprintf("args[['%s']] <- %s", gen_escape_r_string(elem_name), r_elem)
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
    doc_text <- op_type$documentation %||% paste(arg_name)

    return(list(
      args = sprintf("%s = NA", r_arg_name),
      args_init = "list()",
      param_docs_str = sprintf("#' @param %s %s", arg_name, doc_text),
      validation_code = NULL,
      arg_assignments = sprintf("args[['%s']] <- %s", gen_escape_r_string(arg_name), r_arg_name),
      arg_validations = NULL
    ))
  }

  list(
    args = "...",
    args_init = "list(...)",
    param_docs_str = "#' @param ... Additional arguments.",
    validation_code = NULL,
    arg_assignments = NULL,
    arg_validations = NULL
  )
}

gen_detached_docs_vm <- function(wsdl) {
  all_ops <- gen_collect_all_operations(wsdl)
  types <- wsdl$get_type_definitions()

  op_list <- purrr::imap(all_ops, function(op, name) {
    doc <- op$documentation %||% paste("Calling operation", name)
    args_info <- gen_process_operation_args(name, op, types)
    usage_doc <- paste0(gen_quote_r_ident(name), "(", args_info$args, ")")

    list(
      name = name,
      title = doc,
      usage_doc = usage_doc,
      param_docs_str = args_info$param_docs_str,
      alias = name
    )
  })

  list(detached_docs = purrr::set_names(op_list, NULL))
}

gen_build_client_view_model <- function(wsdl) {
  all_ops <- gen_collect_all_operations(wsdl)
  types <- wsdl$get_type_definitions()
  tns <- wsdl$get_target_namespace()

  op_list <- purrr::imap(all_ops, function(op, name) {
    doc <- op$documentation %||% paste("Call operation", name)
    input_element <- gen_resolve_input_element(op, name)
    args_info <- gen_process_operation_args(name, op, types)

    list(
      name = gen_escape_r_string(name),
      r_name = gen_quote_r_ident(name),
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
