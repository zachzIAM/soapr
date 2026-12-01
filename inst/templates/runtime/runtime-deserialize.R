soap_is_xsi_nil <- function(node) {
  nil_attr <- xml2::xml_attr(
    node,
    "xsi:nil",
    ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")
  )
  if (is.na(nil_attr)) {
    nil_attr <- xml2::xml_attr(node, "xsi:nil")
  }
  !is.na(nil_attr) && tolower(trimws(nil_attr)) %in% c("true", "1")
}

soap_resolve_xsi_type <- function(node, schema = NULL) {
  xsi_type <- xml2::xml_attr(
    node,
    "xsi:type",
    ns = c(xsi = "http://www.w3.org/2001/XMLSchema-instance")
  )
  if (is.na(xsi_type)) {
    xsi_type <- xml2::xml_attr(node, "xsi:type")
  }
  if (is.na(xsi_type) || !nzchar(trimws(xsi_type))) {
    return(NULL)
  }
  local_type <- gsub("^.*:", "", trimws(xsi_type))
  if (!is.null(schema) && !is.null(schema[[local_type]])) {
    return(local_type)
  }
  builtin_types <- c(
    "int", "integer", "long", "short", "byte",
    "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
    "nonNegativeInteger", "positiveInteger",
    "decimal", "float", "double", "boolean", "string",
    "date", "dateTime", "base64Binary"
  )
  if (local_type %in% builtin_types) {
    return(local_type)
  }
  NULL
}

soap_deserialize_dynamic <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL
) {
  children <- xml2::xml_children(node)

  if (length(children) == 0L) {
    val <- xml2::xml_text(node)
    converted <- soap_convert_builtin_type(val, type_name)
    if (!is.null(instantiate_leaf)) {
      parsed <- tryCatch(instantiate_leaf(type_name, converted), error = function(e) NULL)
      if (!is.null(parsed)) {
        return(parsed)
      }
    }
    return(converted)
  }

  res <- list()
  for (child in children) {
    child_name <- xml2::xml_name(child)
    local_child_name <- gsub("^.*:", "", child_name)

    child_val <- soap_deserialize(
      child,
      local_child_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    )

    if (!local_child_name %in% names(res)) {
      res[[local_child_name]] <- child_val
    } else {
      current <- res[[local_child_name]]
      if (inherits(current, "soap_object") || is.atomic(current)) {
        res[[local_child_name]] <- list(current, child_val)
      } else {
        res[[local_child_name]][[length(current) + 1L]] <- child_val
      }
    }
  }

  attrs <- xml2::xml_attrs(node)
  if (length(attrs) > 0L) {
    attributes(res) <- c(attributes(res), as.list(attrs))
  }

  if (!is.null(instantiate_complex)) {
    parsed <- tryCatch(instantiate_complex(type_name, res), error = function(e) NULL)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      return(parsed)
    }
  }

  class(res) <- c("soap_object", "list")
  attr(res, "soap_type") <- type_name
  res
}

soap_deserialize <- function(
  node,
  type_name,
  schema,
  instantiate_complex = NULL,
  instantiate_leaf = NULL
) {
  xsi_type <- soap_resolve_xsi_type(node, schema)
  if (!is.null(xsi_type) && !identical(xsi_type, type_name)) {
    type_name <- xsi_type
  }

  if (soap_is_xsi_nil(node)) {
    resolved_type <- type_name
    visited_nil <- character(0)
    while (
      !is.null(schema[[resolved_type]]) &&
        identical(schema[[resolved_type]]$kind, "element") &&
        !is.null(schema[[resolved_type]]$type) &&
        !resolved_type %in% visited_nil
    ) {
      visited_nil <- c(visited_nil, resolved_type)
      resolved_type <- schema[[resolved_type]]$type
    }
    nil_def <- schema[[resolved_type]]
    if (!is.null(nil_def) && identical(nil_def$kind, "complex")) {
      return(NULL)
    }
    if (!is.null(nil_def) && identical(nil_def$kind, "simple")) {
      base_type <- if (!is.null(nil_def$base)) nil_def$base else "xsd:string"
      return(soap_convert_builtin_type(NA, base_type))
    }
    return(soap_convert_builtin_type(NA, resolved_type))
  }

  if (is.null(schema[[type_name]])) {
    if (length(xml2::xml_children(node)) == 0L) {
      val <- xml2::xml_text(node)
      return(soap_convert_builtin_type(val, type_name))
    }
    return(soap_deserialize_dynamic(
      node,
      type_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    ))
  }

  type_def <- schema[[type_name]]

  if (type_def$kind == "simple") {
    val <- xml2::xml_text(node)
    base_type <- if (!is.null(type_def$base)) type_def$base else "xsd:string"
    return(soap_convert_builtin_type(val, base_type))
  }

  if (type_def$kind == "element") {
    if (!is.null(type_def$type) && type_def$type != type_name && type_def$type != "") {
      return(soap_deserialize(
        node,
        type_def$type,
        schema,
        instantiate_complex = instantiate_complex,
        instantiate_leaf = instantiate_leaf
      ))
    }
    return(soap_deserialize_dynamic(
      node,
      type_name,
      schema,
      instantiate_complex = instantiate_complex,
      instantiate_leaf = instantiate_leaf
    ))
  }

  obj <- list()

  for (attr_name in names(type_def$attributes)) {
    attr_val <- xml2::xml_attr(node, attr_name)
    if (
      is.na(attr_val) &&
        !is.null(type_def$target_namespace) &&
        length(type_def$target_namespace) == 1L &&
        !is.na(type_def$target_namespace) &&
        nzchar(type_def$target_namespace)
    ) {
      attr_val <- xml2::xml_attr(
        node,
        paste0("ns:", attr_name),
        ns = c(ns = type_def$target_namespace)
      )
    }
    if (!is.na(attr_val)) {
      attr_type <- type_def$attributes[[attr_name]]$type
      obj[[attr_name]] <- soap_convert_builtin_type(attr_val, attr_type)
    } else {
      obj[[attr_name]] <- NA
    }
  }

  if (isTRUE(type_def$simple_content)) {
    val_field <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
    raw_text <- xml2::xml_text(node)
    base_type <- if (!is.null(type_def$base)) type_def$base else "xsd:string"
    if (!is.null(schema[[base_type]]) && identical(schema[[base_type]]$kind, "simple")) {
      base_type <- if (!is.null(schema[[base_type]]$base)) schema[[base_type]]$base else "xsd:string"
    }
    if (!nzchar(trimws(raw_text)) && !identical(gsub("^.*:", "", base_type), "string")) {
      raw_text <- NA_character_
    }
    obj[[val_field]] <- soap_convert_builtin_type(raw_text, base_type)
  }

  children <- xml2::xml_children(node)
  child_names <- xml2::xml_name(children)
  null_fields <- character(0)
  for (elem_name in names(type_def$elements)) {
    elem_def <- type_def$elements[[elem_name]]
    matching_children <- children[child_names == elem_name]

    if (length(matching_children) == 0L) {
      if (!is.na(elem_def$maxOccurs) && elem_def$maxOccurs == "unbounded") {
        obj[[elem_name]] <- list()
      } else {
        obj[[elem_name]] <- NA
      }
      next
    }

    child_vals <- lapply(matching_children, function(child) {
      soap_deserialize(
        child,
        elem_def$type,
        schema,
        instantiate_complex = instantiate_complex,
        instantiate_leaf = instantiate_leaf
      )
    })

    if (!is.na(elem_def$maxOccurs) && elem_def$maxOccurs == "unbounded") {
      obj[[elem_name]] <- child_vals
    } else if (is.null(child_vals[[1]])) {
      obj[elem_name] <- list(NULL)
      null_fields <- c(null_fields, elem_name)
    } else {
      obj[[elem_name]] <- child_vals[[1]]
    }
  }

  if (!is.null(instantiate_complex)) {
    parsed <- tryCatch(instantiate_complex(type_name, obj), error = function(e) NULL)
    if (!is.null(parsed) && inherits(parsed, "soap_object")) {
      for (nf in null_fields) {
        parsed[nf] <- list(NULL)
      }
      return(parsed)
    }
  }

  class(obj) <- c("soap_object", "list")
  attr(obj, "soap_type") <- type_name
  attr(obj, "soap_attrs") <- names(type_def$attributes)
  if (isTRUE(type_def$simple_content)) {
    attr(obj, "soap_simple_content") <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
  }
  obj
}

soap_extract_response_object <- function(content, schema, deserialize_fn) {
  if (!inherits(content, "xml_node")) {
    return(NULL)
  }

  body_node <- xml2::xml_find_first(content, ".//*[local-name()='Body']")
  if (is_xml_missing(body_node)) {
    return(NULL)
  }

  body_children <- xml2::xml_children(body_node)
  if (length(body_children) == 0L) {
    return(NULL)
  }

  response_node <- body_children[[1]]
  response_name <- xml2::xml_name(response_node)
  local_name <- gsub("^.*:", "", response_name)

  if (!is.null(schema[[response_name]])) {
    return(deserialize_fn(response_node, response_name))
  }
  if (!is.null(schema[[local_name]])) {
    return(deserialize_fn(response_node, local_name))
  }

  content
}
