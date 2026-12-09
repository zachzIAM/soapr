# Thin static-client runtime bindings delegating to canonical soap_* helpers.

get_active_default_ns <- soap_get_active_default_ns

add_namespaced_child <- soap_add_namespaced_child

build_xml_node <- function(parent, name, value, ns = NULL, elem_def = NULL) {
  soap_build_xml_node(
    parent = parent,
    name = name,
    value = value,
    ns = ns,
    element_form_default = "{{{element_form_default}}}",
    attribute_form_default = "{{{attribute_form_default}}}",
    target_namespace = "{{{target_namespace}}}",
    target_namespace_prefix = "tns",
    schema = get_schema(), # nolint: object_usage_linter.
    elem_def = elem_def
  )
}

get_header_ci <- soap_get_header_ci

deserialize_response <- soap_deserialize_response

handle_fault <- function(response, doc = NULL, call = parent.frame()) {
  soap_handle_fault(response, doc = doc, call = call)
}

parse_xsd_date <- soap_parse_xsd_date

parse_xsd_datetime <- soap_parse_xsd_datetime

convert_builtin_type <- soap_convert_builtin_type

get_soap_envelope_ns <- soap_envelope_ns

build_soap_content_type <- soap_content_type

lookup_ctor_name <- function(key, ctor_map) {
  if (is.null(ctor_map) || !soap_is_nonempty_scalar(key)) {
    return(NULL)
  }
  if (is.list(ctor_map)) {
    return(ctor_map[[key]])
  }
  if (key %in% names(ctor_map)) {
    return(ctor_map[[key]])
  }
  NULL
}

resolve_static_factory_ctor <- function(
  factory,
  t_name,
  schema = NULL,
  cand = NULL,
  factory_names = NULL,
  ctor_map = NULL
) {
  if (is.null(factory) || !soap_is_nonempty_scalar(t_name)) {
    return(NULL)
  }
  if (is.null(factory_names)) {
    factory_names <- names(factory)
  }
  if (is.null(ctor_map) && exists(".soapr_type_constructors", inherits = TRUE)) {
    ctor_map <- get(".soapr_type_constructors", inherits = TRUE)
  }
  mapped <- lookup_ctor_name(t_name, ctor_map)
  if (soap_is_nonempty_scalar(mapped) && mapped %in% factory_names) {
    return(mapped)
  }
  if (t_name %in% factory_names) {
    return(t_name)
  }
  if (is.null(cand) && !is.null(schema)) {
    cand <- soap_resolve_candidate(t_name, schema = schema, domain = "types_first")
  }
  if (!is.null(cand)) {
    mapped <- lookup_ctor_name(cand$key, ctor_map)
    if (soap_is_nonempty_scalar(mapped) && mapped %in% factory_names) {
      return(mapped)
    }
    if (cand$local %in% factory_names) {
      return(cand$local)
    }
  }
  NULL
}

static_make_ctor_cache <- function(factory, schema = NULL) {
  factory_names <- names(factory)
  raw_map <- if (exists(".soapr_type_constructors", inherits = TRUE)) {
    get(".soapr_type_constructors", inherits = TRUE)
  } else {
    NULL
  }
  ctor_map <- if (length(raw_map) > 0L) as.list(raw_map) else NULL
  ctor_cache <- new.env(hash = TRUE, parent = emptyenv())
  function(t_name, cand = NULL) {
    if (!is.character(t_name) || length(t_name) != 1L || is.na(t_name) || !nzchar(t_name)) {
      return(resolve_static_factory_ctor(
        factory,
        t_name,
        schema = schema,
        cand = cand,
        factory_names = factory_names,
        ctor_map = ctor_map
      ))
    }
    hit <- ctor_cache[[t_name]]
    if (is.null(hit)) {
      resolved <- resolve_static_factory_ctor(
        factory,
        t_name,
        schema = schema,
        cand = cand,
        factory_names = factory_names,
        ctor_map = ctor_map
      )
      hit <- if (is.null(resolved)) "" else resolved
      assign(t_name, hit, envir = ctor_cache)
    }
    if (nzchar(hit)) hit else NULL
  }
}

static_instantiate_complex <- function(factory, schema) {
  if (is.null(factory)) {
    return(NULL)
  }
  cached_ctor <- static_make_ctor_cache(factory, schema)
  function(t_name, obj, cand = NULL, validate = FALSE) {
    if (is.null(cand)) {
      cand <- soap_resolve_candidate(t_name, schema = schema, domain = "types_first")
    }
    if (is.null(cand) || !identical(cand$def$kind, "complex")) {
      return(NULL)
    }
    ctor <- cached_ctor(t_name, cand)
    if (is.null(ctor)) {
      return(NULL)
    }
    if (isFALSE(validate)) {
      tdef <- cand$def
      class(obj) <- c("soap_object", "list")
      attr(obj, "soap_type") <- cand$local
      if (soap_is_nonempty_scalar(cand$ns)) {
        attr(obj, "soap_ns") <- cand$ns
      }
      attr(obj, "soap_attrs") <- names(tdef$attributes)
      if (isTRUE(tdef$simple_content)) {
        attr(obj, "soap_simple_content") <- if (!is.null(tdef$value_field)) tdef$value_field else "value"
      }
      return(obj)
    }
    do.call(factory[[ctor]], obj)
  }
}

static_instantiate_leaf <- function(factory, schema = NULL) {
  if (is.null(factory)) {
    return(NULL)
  }
  cached_ctor <- static_make_ctor_cache(factory, schema)
  function(t_name, converted, cand = NULL, validate = FALSE) {
    if (is.null(cand)) {
      cand <- soap_resolve_candidate(t_name, schema = schema, domain = "types_first")
    }
    if (isFALSE(validate) && !is.null(cand) && identical(cand$def$kind, "simple")) {
      return(soap_as_value(converted, cand$local, cand$ns))
    }
    ctor <- cached_ctor(t_name, cand)
    if (!is.null(ctor)) {
      arg_names <- names(formals(factory[[ctor]]))
      if (length(arg_names) > 0L) {
        args <- list()
        args[[arg_names[1]]] <- converted
        return(do.call(factory[[ctor]], args))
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
    instantiate_leaf = static_instantiate_leaf(factory, schema)
  )
}

deserialize <- function(node, type_name, schema, factory = NULL) {
  soap_deserialize(
    node = node,
    type_name = type_name,
    schema = schema,
    instantiate_complex = static_instantiate_complex(factory, schema),
    instantiate_leaf = static_instantiate_leaf(factory, schema)
  )
}

extract_response_object <- function(content, schema, factory, output_element = NULL) {
  soap_extract_response_object(
    content = content,
    schema = schema,
    deserialize_fn = function(node, type_name) deserialize(node, type_name, schema, factory),
    output_element = output_element
  )
}

build_request <- soap_build_request

check_soap_type <- function(obj, expected_type, arg_name, is_repeated = FALSE, call = parent.frame()) {
  if (is.null(obj) || soap_is_nil(obj)) {
    return(invisible(TRUE))
  }

  if (is.list(obj) && !inherits(obj, "soap_object")) {
    obj_names <- names(obj)
    is_named <- !is.null(obj_names) && any(nzchar(obj_names))
    if (is_named) {
      return(invisible(TRUE))
    }
    if (!isTRUE(is_repeated)) {
      if (length(obj) == 0L) {
        soap_abort_type(
          soap_escape_cli_braces(sprintf(
            "Argument '%s' expects a '%s' object, not an empty list().",
            arg_name,
            expected_type
          )),
          type_name = expected_type,
          call = call
        )
      }
      if (length(obj) > 1L) {
        soap_abort_type(
          soap_escape_cli_braces(sprintf(
            "Argument '%s' accepts a single '%s' object, but got %d.",
            arg_name,
            expected_type,
            length(obj)
          )),
          type_name = expected_type,
          call = call
        )
      }
    }
    for (i in seq_along(obj)) {
      check_soap_type(obj[[i]], expected_type, sprintf("%s[[%d]]", arg_name, i), is_repeated = FALSE, call = call)
    }
    return(invisible(TRUE))
  }

  if (is.atomic(obj) && length(obj) == 1 && is.na(obj)) {
    return(invisible(TRUE))
  }

  if (!inherits(obj, "soap_object")) {
    actual_cls <- class(obj)[1]
    soap_abort_type(
      soap_escape_cli_braces(
        sprintf(
          "Argument '%s' must be an object of class 'soap_object', but got '%s'.",
          arg_name,
          actual_cls
        )
      ),
      type_name = expected_type,
      call = call
    )
  }

  actual_type <- attr(obj, "soap_type")
  actual_ns <- attr(obj, "soap_ns")
  # nolint next: object_usage_linter.
  if (!soap_is_subtype(actual_type, expected_type, get_schema(), actual_ns = actual_ns)) {
    actual_label <- soap_format_qname(actual_type, actual_ns)
    soap_abort_type(
      soap_escape_cli_braces(
        sprintf(
          "Argument '%s' must be of SOAP type '%s', but got '%s'.",
          arg_name,
          expected_type,
          actual_label
        )
      ),
      type_name = expected_type,
      call = call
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

#' Print a SOAP Value
#'
#' @param x A \code{soap_value} instance.
#' @param ... Additional arguments (unused).
#' @return Invisibly returns \code{x}.
#' @export
print.soap_value <- function(x, ...) {
  soap_print_value(x)
  invisible(x)
}
