# Thin static-client runtime bindings delegating to canonical soap_* helpers.

get_active_default_ns <- soap_get_active_default_ns

add_namespaced_child <- soap_add_namespaced_child

build_xml_node <- function(parent, name, value, ns = NULL) {
  soap_build_xml_node(
    parent = parent,
    name = name,
    value = value,
    ns = ns,
    element_form_default = "{{{element_form_default}}}",
    attribute_form_default = "{{{attribute_form_default}}}",
    target_namespace = "{{{target_namespace}}}",
    target_namespace_prefix = "tns"
  )
}

get_header_ci <- soap_get_header_ci

deserialize_response <- soap_deserialize_response

handle_fault <- function(response) {
  soap_handle_fault(response)
}

parse_xsd_date <- soap_parse_xsd_date

parse_xsd_datetime <- soap_parse_xsd_datetime

convert_builtin_type <- soap_convert_builtin_type

get_soap_envelope_ns <- soap_envelope_ns

build_soap_content_type <- soap_content_type

static_instantiate_complex <- function(factory, schema) {
  if (is.null(factory)) {
    return(NULL)
  }
  function(t_name, obj) {
    if (
      t_name %in% names(factory) &&
        !is.null(schema[[t_name]]) &&
        identical(schema[[t_name]]$kind, "complex")
    ) {
      return(do.call(factory[[t_name]], obj))
    }
    NULL
  }
}

static_instantiate_leaf <- function(factory) {
  if (is.null(factory)) {
    return(NULL)
  }
  function(t_name, converted) {
    if (t_name %in% names(factory)) {
      arg_names <- names(formals(factory[[t_name]]))
      if (length(arg_names) > 0L) {
        args <- list()
        args[[arg_names[1]]] <- converted
        return(do.call(factory[[t_name]], args))
      }
    }
    NULL
  }
}

deserialize_dynamic <- function(node, type_name, schema, factory = NULL) {
  soap_deserialize_dynamic(
    node = node,
    type_name = type_name,
    schema = schema,
    instantiate_complex = static_instantiate_complex(factory, schema),
    instantiate_leaf = static_instantiate_leaf(factory)
  )
}

deserialize <- function(node, type_name, schema, factory = NULL) {
  soap_deserialize(
    node = node,
    type_name = type_name,
    schema = schema,
    instantiate_complex = static_instantiate_complex(factory, schema),
    instantiate_leaf = static_instantiate_leaf(factory)
  )
}

extract_response_object <- function(content, schema, factory) {
  soap_extract_response_object(
    content = content,
    schema = schema,
    deserialize_fn = function(node, type_name) deserialize(node, type_name, schema, factory)
  )
}

build_transport_config <- function(config, action = "", soap_version = "1.1") {
  ct <- build_soap_content_type(action = action, soap_version = soap_version)
  req_config <- if (is.list(config)) config else list()
  extra_headers <- if (identical(soap_version, "1.2")) {
    c("Content-Type" = ct)
  } else {
    c("Content-Type" = ct, SOAPAction = if (is.null(action)) "" else action)
  }
  req_config$headers <- c(req_config$headers, extra_headers)
  req_config
}

check_soap_type <- function(obj, expected_type, arg_name) {
  if (is.list(obj) && !inherits(obj, "soap_object")) {
    for (i in seq_along(obj)) {
      check_soap_type(obj[[i]], expected_type, sprintf("%s[[%d]]", arg_name, i))
    }
    return(invisible(TRUE))
  }

  if (is.atomic(obj) && length(obj) == 1 && is.na(obj)) {
    return(invisible(TRUE))
  }

  if (!inherits(obj, "soap_object")) {
    stop(
      sprintf(
        "Argument '%s' must be an object of class 'soap_object', but got '%s'.",
        arg_name,
        class(obj)[1]
      ),
      call. = FALSE
    )
  }

  actual_type <- attr(obj, "soap_type")
  if (!identical(actual_type, expected_type)) {
    stop(
      sprintf(
        "Argument '%s' must be of SOAP type '%s', but got '%s'.",
        arg_name,
        expected_type,
        actual_type
      ),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Print a SOAP Object
#'
#' @param x A \code{soap_object} instance.
#' @param ... Additional arguments (unused).
#' @return Invisibly returns \code{x}.
#' @export
print.soap_object <- function(x, ...) {
  soap_print_object(x)
  invisible(x)
}
