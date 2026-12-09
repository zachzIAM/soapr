#' Factory Class
#'
#' Creates and deserializes \code{soap_object} instances and converts R values
#' according to parsed WSDL/XSD schemas.
#'
#' @details
#' Unambiguous type names work directly with bare local names
#' (\code{factory$create("Order", ...)}). When multiple namespaces define the same
#' local name (such as \code{billing:Header} vs \code{shipping:Header}), pass
#' \code{ns = "<uri>"}, expanded QName \code{"{<uri>}Header"}, or a unique WSDL
#' prefix \code{"<prefix>:Header"}. Passing an ambiguous bare name throws an
#' informative error listing all matching namespaces.
#'
#' @examples
#' tmp <- tempfile(fileext = ".wsdl")
#' writeLines(c(
#'   '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"',
#'   '             xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
#'   '             xmlns:bill="urn:billing" xmlns:ship="urn:shipping"',
#'   '             targetNamespace="urn:orders">',
#'   '  <types>',
#'   '    <xsd:schema targetNamespace="urn:billing">',
#'   '      <xsd:complexType name="Header"><xsd:sequence>',
#'   '        <xsd:element name="InvoiceId" type="xsd:string"/>',
#'   '      </xsd:sequence></xsd:complexType>',
#'   '    </xsd:schema>',
#'   '    <xsd:schema targetNamespace="urn:shipping">',
#'   '      <xsd:complexType name="Header"><xsd:sequence>',
#'   '        <xsd:element name="Carrier" type="xsd:string"/>',
#'   '      </xsd:sequence></xsd:complexType>',
#'   '    </xsd:schema>',
#'   '    <xsd:schema targetNamespace="urn:orders">',
#'   '      <xsd:complexType name="Order"><xsd:sequence>',
#'   '        <xsd:element name="Id" type="xsd:string"/>',
#'   '      </xsd:sequence></xsd:complexType>',
#'   '    </xsd:schema>',
#'   '  </types>',
#'   '</definitions>'
#' ), tmp)
#' factory <- Factory$new(WSDLParser$new(tmp))
#' factory$list_namespaces()
#'
#' # Unambiguous bare name
#' order <- factory$create("Order", Id = "ORD-1")
#'
#' # Colliding names disambiguated by namespace, expanded QName, or prefix
#' bill_hdr <- factory$create("Header", ns = "urn:billing", InvoiceId = "INV-1")
#' ship_hdr <- factory$create("{urn:shipping}Header", Carrier = "UPS")
#' attr(ship_hdr, "soap_ns")
#' unlink(tmp)
#'
#' @export
Factory <- R6::R6Class(
  "Factory",
  public = list(
    #' @field wsdl The WSDLParser instance.
    wsdl = NULL,
    #' @field types List of type definitions.
    types = NULL,

    #' @description
    #' Initialize the Factory.
    #' @param wsdl A WSDLParser instance.
    initialize = function(wsdl) {
      self$wsdl <- wsdl
      self$types <- wsdl$get_type_definitions()
    },

    #' @description
    #' Create a new object of a given type.
    #' @param type_name The name of the type to create (bare local name when unique,
    #'   expanded QName \code{"{namespace}localName"}, or prefixed \code{"prefix:localName"}).
    #' @param ... Named arguments to initialize the object fields (or value for simple types).
    #' @param ns Optional target namespace URI to disambiguate colliding type names.
    #' @return A list representing the object (with \code{soap_type} and \code{soap_ns}
    #'   attributes), or converted scalar/default for simple types.
    create = function(type_name, ..., ns = NULL) {
      args <- list(...)

      # Handle standard XSD types if requested directly
      if (soap_is_nonempty_scalar(type_name) && (grepl("^xsd:", type_name) || identical(ns, soap_xsd_ns_uri()))) {
        return(self$convert_builtin_type(NA, type_name))
      }

      cand <- soap_resolve_candidate(
        type_name,
        ns = ns,
        schema = self$types,
        domain = "types_first",
        error_on_missing = TRUE,
        error_on_ambiguous = TRUE,
        call_hint = "factory$create"
      )
      private$create_from_candidate(cand, args)
    },

    #' @description
    #' Convert a list to a SOAP object of a given type.
    #' @param data The list to convert.
    #' @param type_name The target type name.
    #' @param ns Optional namespace URI to disambiguate colliding type names.
    #' @return The converted soap_object.
    from_list = function(data, type_name, ns = NULL) {
      cand <- soap_resolve_candidate(
        type_name,
        ns = ns,
        schema = self$types,
        domain = "types_first",
        error_on_missing = TRUE,
        error_on_ambiguous = TRUE,
        call_hint = "factory$from_list"
      )
      type_def <- cand$def
      local_name <- cand$local
      type_ns <- cand$ns

      if (type_def$kind == "simple") {
        base <- type_def$base %||% "xsd:string"
        if (!is.null(type_def$values) && length(type_def$values) > 0L) {
          soap_validate_enum(data, type_def$values, local_name)
        }
        return(soap_as_value(self$convert_builtin_type(data, base), local_name, type_ns))
      }

      obj <- list()
      data_names <- names(data)
      attr_names <- names(type_def$attributes) %||% character(0)
      elem_names <- names(type_def$elements) %||% character(0)
      val_field <- if (isTRUE(type_def$simple_content)) {
        type_def$value_field %||% "value"
      } else {
        NULL
      }
      valid_fields <- unique(c(attr_names, elem_names, val_field))
      extra_names <- if (!is.null(data_names)) {
        setdiff(data_names[nzchar(data_names)], valid_fields)
      } else {
        character(0)
      }
      if (length(extra_names) > 0L && isTRUE(getOption("soapr.strict_fields", TRUE))) {
        valid_str <- if (length(valid_fields) > 0L) paste(valid_fields, collapse = ", ") else "(none)"
        extra_str <- paste(sprintf("'%s'", extra_names), collapse = ", ")
        soap_abort_type(
          soap_escape_cli_braces(c(
            sprintf("Unknown field(s) %s for type '%s'.", extra_str, local_name),
            "i" = paste0("Valid fields: ", valid_str)
          ))
        )
      }

      # 1. Attributes (in schema order)
      for (attr_name in attr_names) {
        attr_def <- type_def$attributes[[attr_name]]
        private$validate_enum_field(attr_name, attr_def, data, data_names, local_name, check_required = FALSE)
        if (!is.null(data[[attr_name]])) {
          obj[[attr_name]] <- data[[attr_name]]
        } else {
          default_val <- attr_def$default
          if (!is.null(default_val) && length(default_val) == 1L && !is.na(default_val)) {
            obj[[attr_name]] <- self$convert_builtin_type(default_val, attr_def$type)
          } else {
            obj[[attr_name]] <- NA
          }
        }
      }

      # 2. Elements (in schema order)
      for (elem_name in elem_names) {
        elem_def <- type_def$elements[[elem_name]]
        private$validate_enum_field(elem_name, elem_def, data, data_names, local_name, check_required = FALSE)
        if (!is.null(data[[elem_name]])) {
          obj[[elem_name]] <- data[[elem_name]]
        } else {
          default_val <- elem_def$default
          if (!is.null(default_val) && length(default_val) == 1L && !is.na(default_val)) {
            obj[[elem_name]] <- self$convert_builtin_type(default_val, elem_def$type)
          } else if (soap_max_occurs_is_repeated(elem_def$maxOccurs)) {
            obj[[elem_name]] <- list()
          } else {
            obj[[elem_name]] <- NA
          }
        }
      }

      if (isTRUE(type_def$simple_content)) {
        if (!is.null(data[[val_field]])) {
          obj[[val_field]] <- data[[val_field]]
        } else {
          obj[[val_field]] <- NA
        }
        attr(obj, "soap_simple_content") <- val_field
      }

      for (extra_name in extra_names) {
        obj[[extra_name]] <- data[[extra_name]]
      }

      class(obj) <- c("soap_object", "list")
      attr(obj, "soap_type") <- local_name
      if (soap_is_nonempty_scalar(type_ns)) {
        attr(obj, "soap_ns") <- type_ns
      }
      attr(obj, "soap_attrs") <- names(type_def$attributes)

      return(obj)
    },

    #' @description
    #' Get a list of available type names.
    #' @param qualified Logical; if \code{TRUE}, return expanded QNames
    #'   (\code{"{namespace}localName"}) from the schema registry.
    #' @return Character vector of type names.
    get_type_names = function(qualified = FALSE) {
      if (isTRUE(qualified)) {
        cands <- soap_collect_candidates(soap_as_registry(self$types))
        return(unique(vapply(cands, `[[`, character(1), "key")))
      }
      return(names(self$types))
    },

    #' @description
    #' List discovered schema target namespaces mapped by preferred prefix.
    #' @return A named character vector of namespace URIs keyed by prefix
    #'   (or \code{""} when unbound).
    list_namespaces = function() {
      soap_list_namespaces(self$types)
    },

    #' @description
    #' Deserialize an XML node into an R object.
    #' @param node The xml_node to deserialize.
    #' @param type_name The expected type name (or expanded QName).
    #' @param ns Optional namespace URI to disambiguate colliding type names.
    #' @return The deserialized R object.
    deserialize = function(node, type_name, ns = NULL) {
      target <- if (soap_is_nonempty_scalar(ns)) soap_format_qname(type_name, ns) else type_name
      hooks <- private$make_deserialize_hooks()
      soap_deserialize(
        node = node,
        type_name = target,
        schema = self$types,
        instantiate_complex = hooks$instantiate_complex,
        instantiate_leaf = hooks$instantiate_leaf
      )
    },

    #' @description
    #' Dynamically deserialize unknown structures
    #' @param node The xml node
    #' @param type_name The requested type name
    #' @param ns Optional namespace URI to disambiguate colliding type names.
    deserialize_dynamic = function(node, type_name, ns = NULL) {
      target <- if (soap_is_nonempty_scalar(ns)) soap_format_qname(type_name, ns) else type_name
      hooks <- private$make_deserialize_hooks()
      soap_deserialize_dynamic(
        node = node,
        type_name = target,
        schema = self$types,
        instantiate_complex = hooks$instantiate_complex,
        instantiate_leaf = hooks$instantiate_leaf
      )
    },

    #' @description
    #' Convert a value to a built-in R type.
    #' @param val The value to convert.
    #' @param type_name The XSD type name.
    #' @return The converted value.
    convert_builtin_type = function(val, type_name) {
      soap_convert_builtin_type(val, type_name)
    },

    #' @description
    #' Print a concise summary of the Factory.
    #' @param ... Additional arguments (unused).
    #' @return Invisibly returns \code{self}.
    print = function(...) {
      soap_print_factory_summary(self$types, title = "<soapr::Factory>")
      invisible(self)
    },

    #' @description
    #' Describe a WSDL schema type.
    #' @param name Type name to inspect (local name, \code{"{ns}local"}, or \code{"prefix:local"}).
    #' @param ns Optional namespace URI to disambiguate colliding type names.
    #' @return Invisibly returns the type definition list.
    describe_type = function(name, ns = NULL) {
      soap_describe_type(name, self$types, ns = ns)
    }
  ),
  private = list(
    validate_enum_field = function(item_name, item_def, args, arg_names, owner_name, check_required = TRUE) {
      choices <- soap_enum_choices(item_def, self$types)
      if (is.null(choices)) {
        return(invisible(NULL))
      }
      is_supplied <- !is.null(arg_names) && item_name %in% arg_names
      if (is_supplied) {
        soap_validate_enum(args[[item_name]], choices, item_name)
      } else if (check_required && soap_item_is_required(item_def)) {
        soap_abort_type(
          soap_escape_cli_braces(
            sprintf("Required argument `%s` is missing for type '%s'.", item_name, owner_name)
          ),
          type_name = owner_name
        )
      }
      invisible(NULL)
    },

    create_from_candidate = function(cand, args, validate = TRUE) {
      type_def <- cand$def
      local_name <- cand$local
      type_ns <- cand$ns

      if (type_def$kind == "simple") {
        base <- type_def$base %||% "xsd:string"

        val <- if (length(args) > 0) args[[1]] else NA
        if (!is.null(names(args)) && !is.null(args[["value"]])) {
          val <- args[["value"]]
        }
        if (isTRUE(validate) && !is.null(type_def$values) && length(type_def$values) > 0L) {
          soap_validate_enum(val, type_def$values, local_name)
        }
        return(soap_as_value(self$convert_builtin_type(val, base), local_name, type_ns))
      }

      if (type_def$kind == "element") {
        elem_target <- soap_first_nonempty(type_def$type_qname, type_def$type)
        if (soap_is_nonempty_scalar(elem_target)) {
          target_cand <- soap_resolve_candidate(elem_target, schema = self$types, domain = "types_first")
          if (!is.null(target_cand) && !identical(target_cand$key, cand$key)) {
            return(private$create_from_candidate(target_cand, args, validate = validate))
          }
        }
        arg_name <- type_def$name
        val <- if (length(args) > 0) args[[1]] else NA
        if (!is.null(names(args)) && !is.null(args[[arg_name]])) {
          val <- args[[arg_name]]
        }
        return(soap_as_value(self$convert_builtin_type(val, type_def$type %||% "xsd:string"), local_name, type_ns))
      }

      obj <- list()
      arg_names <- names(args)

      # Add attributes
      for (attr_name in names(type_def$attributes)) {
        attr_def <- type_def$attributes[[attr_name]]
        if (isTRUE(validate)) {
          private$validate_enum_field(attr_name, attr_def, args, arg_names, local_name)
        }

        if (!is.null(args[[attr_name]])) {
          obj[[attr_name]] <- args[[attr_name]]
        } else {
          default_val <- attr_def$default
          if (!is.null(default_val) && length(default_val) == 1L && !is.na(default_val)) {
            obj[[attr_name]] <- self$convert_builtin_type(default_val, attr_def$type)
          } else {
            obj[[attr_name]] <- NA
          }
        }
      }

      # Add elements
      for (elem_name in names(type_def$elements)) {
        elem_def <- type_def$elements[[elem_name]]
        if (isTRUE(validate)) {
          private$validate_enum_field(elem_name, elem_def, args, arg_names, local_name)
        }

        if (!is.null(args[[elem_name]])) {
          obj[[elem_name]] <- args[[elem_name]]
        } else {
          default_val <- elem_def$default

          if (!is.null(default_val) && length(default_val) == 1L && !is.na(default_val)) {
            obj[[elem_name]] <- self$convert_builtin_type(default_val, elem_def$type)
          } else if (soap_max_occurs_is_repeated(elem_def$maxOccurs)) {
            obj[[elem_name]] <- list()
          } else {
            obj[[elem_name]] <- NA
          }
        }
      }

      # Add text content field for simpleContent types
      if (isTRUE(type_def$simple_content)) {
        val_field <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
        if (!is.null(args[[val_field]])) {
          obj[[val_field]] <- args[[val_field]]
        } else if (length(args) > 0L && (is.null(names(args)) || !nzchar(names(args)[1]))) {
          obj[[val_field]] <- args[[1]]
        } else {
          obj[[val_field]] <- NA
        }
      }

      class(obj) <- c("soap_object", "list")
      attr(obj, "soap_type") <- local_name
      if (soap_is_nonempty_scalar(type_ns)) {
        attr(obj, "soap_ns") <- type_ns
      }
      attr(obj, "soap_attrs") <- names(type_def$attributes)
      if (isTRUE(type_def$simple_content)) {
        attr(obj, "soap_simple_content") <- if (!is.null(type_def$value_field)) type_def$value_field else "value"
      }

      obj
    },

    make_deserialize_hooks = function() {
      schema <- self$types
      list(
        instantiate_complex = function(t_name, obj, cand = NULL, validate = FALSE) {
          if (is.null(cand)) {
            cand <- soap_resolve_candidate(t_name, schema = schema, domain = "types_first")
          }
          if (!is.null(cand) && identical(cand$def$kind, "complex")) {
            return(private$create_from_candidate(cand, obj, validate = validate))
          }
          NULL
        },
        instantiate_leaf = function(t_name, converted, cand = NULL, validate = FALSE) {
          if (is.null(cand)) {
            cand <- soap_resolve_candidate(t_name, schema = schema, domain = "types_first")
          }
          if (!is.null(cand)) {
            return(private$create_from_candidate(cand, list(converted), validate = validate))
          }
          NULL
        }
      )
    }
  )
)

#' Print a SOAP Object
#'
#' Formats and prints a \code{soap_object} instance concisely, showing its
#' SOAP type, attributes, and field values.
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
#' Formats and prints a \code{soap_value} instance concisely, showing its
#' SOAP type, formatted value, and namespace.
#'
#' @param x A \code{soap_value} instance.
#' @param ... Additional arguments (unused).
#' @return Invisibly returns \code{x}.
#' @export
print.soap_value <- function(x, ...) {
  soap_print_value(x)
  invisible(x)
}
