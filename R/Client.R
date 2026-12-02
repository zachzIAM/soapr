#' Client Class
#'
#' Executes SOAP 1.1 and SOAP 1.2 operations for a selected port, serializing
#' typed \code{soap_object} or nested list arguments and deserializing responses
#' using the operation's declared \code{output_element} QName (falling back to
#' body-child matching when absent).
#'
#' @examples
#' tmp <- tempfile(fileext = ".wsdl")
#' writeLines(c(
#'   '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"',
#'   '             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
#'   '             xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
#'   '             xmlns:tns="urn:orders" targetNamespace="urn:orders">',
#'   '  <types><xsd:schema targetNamespace="urn:orders">',
#'   '    <xsd:element name="Ping"><xsd:complexType><xsd:sequence>',
#'   '      <xsd:element name="Msg" type="xsd:string"/>',
#'   '    </xsd:sequence></xsd:complexType></xsd:element>',
#'   '    <xsd:element name="PingResponse"><xsd:complexType><xsd:sequence>',
#'   '      <xsd:element name="Reply" type="xsd:string"/>',
#'   '    </xsd:sequence></xsd:complexType></xsd:element>',
#'   '  </xsd:schema></types>',
#'   '  <message name="In"><part name="parameters" element="tns:Ping"/></message>',
#'   '  <message name="Out"><part name="parameters" element="tns:PingResponse"/></message>',
#'   '  <portType name="PT"><operation name="Ping">',
#'   '    <input message="tns:In"/><output message="tns:Out"/>',
#'   '  </operation></portType>',
#'   '  <binding name="B" type="tns:PT">',
#'   '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
#'   '    <operation name="Ping"><soap:operation soapAction="urn:Ping"/></operation>',
#'   '  </binding>',
#'   '  <service name="S"><port name="P" binding="tns:B">',
#'   '    <soap:address location="https://example.com/soap"/>',
#'   '  </port></service>',
#'   '</definitions>'
#' ), tmp)
#' mock_tx <- function(req) {
#'   httr2::response(
#'     status_code = 200L,
#'     url = req$url,
#'     headers = list("Content-Type" = "text/xml; charset=utf-8"),
#'     body = charToRaw(paste0(
#'       '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
#'       '<soap:Body><PingResponse xmlns="urn:orders">',
#'       '<Reply>pong</Reply></PingResponse></soap:Body></soap:Envelope>'
#'     ))
#'   )
#' }
#' svc <- soap_client(tmp, transport = mock_tx)
#' svc$client$Ping(Msg = "hello")$Reply
#' unlink(tmp)
#'
#' @export
Client <- R6::R6Class(
  "Client",
  lock_objects = FALSE,
  public = list(
    #' @field wsdl The WSDLParser instance.
    wsdl = NULL,
    #' @field port_def The port definition.
    port_def = NULL,
    #' @field factory The TypeFactory instance.
    factory = NULL,
    #' @field operations List of operations.
    operations = NULL,
    #' @field target_namespace The target namespace.
    target_namespace = NULL,
    #' @field config Optional httr2 request modifier function or configuration list.
    config = NULL,
    #' @field serializer The XMLSerializer instance.
    serializer = NULL,
    #' @field transport The transport function.
    transport = NULL,
    #' @field headers List of SOAP headers.
    headers = NULL,
    #' @field last_request List with details of the most recent outgoing request.
    last_request = NULL,
    #' @field last_response List with raw response and parsed XML of the most recent response.
    last_response = NULL,
    #' @field verbose Logical, whether to print debug info.
    verbose = FALSE,
    #' @field persist_cookies Logical, whether to preserve HTTP session cookies across requests.
    persist_cookies = TRUE,
    #' @field cookie_file File path to the per-client cookie jar when \code{persist_cookies = TRUE}.
    cookie_file = NULL,

    #' @description
    #' Initialize the Client.
    #' @param wsdl A WSDLParser instance.
    #' @param port_def A port definition list (optional).
    #' @param factory A TypeFactory instance (optional).
    #' @param transport A function taking an \code{httr2_request} and returning an \code{httr2_response}
    #'   (default: \code{httr2::req_perform}).
    #' @param verbose Logical, whether to print debug info (default: FALSE).
    #' @param config Optional \code{httr2} request modifier function or configuration list (default: NULL).
    #' @param persist_cookies Logical; if \code{TRUE}, persist HTTP session cookies across
    #'   requests on this client using \code{httr2::req_cookie_preserve()} (default: \code{TRUE}).
    #' @param cookie_file Optional path to a Netscape cookie jar file; when \code{NULL} and
    #'   \code{persist_cookies = TRUE}, a dedicated temporary cookie file is created per client
    #'   and removed on finalization (default: \code{NULL}).
    initialize = function(wsdl,
                          port_def = NULL,
                          factory = NULL,
                          transport = httr2::req_perform,
                          verbose = FALSE,
                          config = NULL,
                          persist_cookies = TRUE,
                          cookie_file = NULL) {
      if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
        soap_abort("{.arg verbose} must be {.code TRUE} or {.code FALSE}.", call = parent.frame())
      }
      jar <- soap_init_cookie_jar(
        persist_cookies = persist_cookies,
        cookie_file = cookie_file,
        call = parent.frame()
      )
      self$wsdl <- wsdl
      if (is.null(port_def)) {
        # Default to first port of first service
        self$port_def <- self$wsdl$get_services()[[1]]$ports[[1]]
      } else {
        self$port_def <- port_def
      }
      if (is.null(factory)) {
        self$factory <- Factory$new(wsdl)
      } else {
        self$factory <- factory
      }
      self$target_namespace <- self$wsdl$get_target_namespace()
      self$verbose <- verbose
      self$config <- config
      self$persist_cookies <- isTRUE(persist_cookies)
      self$cookie_file <- jar$path
      private$owns_cookie_file <- jar$owned
      self$operations <- self$wsdl$get_operations(self$port_def$binding)
      self$serializer <- XMLSerializer$new(
        element_form_default = self$wsdl$element_form_default,
        attribute_form_default = self$wsdl$attribute_form_default,
        target_namespace = self$target_namespace,
        schema = self$factory$types
      )
      self$transport <- if (is.null(transport)) httr2::req_perform else transport
      self$headers <- list()
      self$last_request <- NULL
      self$last_response <- NULL

      # Dynamically add methods for each operation
      for (op in self$operations) {
        self$add_operation_method(op)
      }
    },

    #' @description
    #' Add a SOAP header.
    #' @param node An xml_node object representing the header.
    add_header = function(node) {
      self$headers <- c(self$headers, list(node))
      invisible(self)
    },

    #' @description
    #' Clear all attached SOAP headers.
    clear_headers = function() {
      self$headers <- list()
      invisible(self)
    },

    #' @description
    #' Clear any persisted HTTP session cookies stored for this client.
    #' @return Invisibly returns \code{self}.
    clear_cookies = function() {
      soap_clear_cookie_jar(self$cookie_file)
      invisible(self)
    },

    #' @description
    #' Add a method for an operation to the client.
    #' @param op The operation definition.
    add_operation_method = function(op) {
      self[[op$name]] <- function(...) {
        args <- list(...)
        self$call_operation(op, args)
      }
    },

    #' @description
    #' Call a SOAP operation.
    #' @param op The operation definition.
    #' @param args A list of arguments for the operation.
    #' @return The result of the operation.
    call_operation = function(op, args) {
      soap_version <- self$port_def$soap_version %||% "1.1"

      # Construct SOAP Envelope
      envelope <- xml2::xml_new_root(
        "soap:Envelope",
        "xmlns:soap" = soap_envelope_ns(soap_version),
        "xmlns:xsi" = "http://www.w3.org/2001/XMLSchema-instance",
        "xmlns:xsd" = "http://www.w3.org/2001/XMLSchema",
        "xmlns:tns" = self$target_namespace
      )

      # Add Headers if present
      if (length(self$headers) > 0) {
        header_node <- xml2::xml_add_child(envelope, "soap:Header")
        for (h in self$headers) {
          xml2::xml_add_child(header_node, h)
        }
      }

      body <- xml2::xml_add_child(envelope, "soap:Body")

      # Use default namespace for the operation wrapper element and its children
      input_elem <- if (
        !is.null(op$input_element) &&
          length(op$input_element) == 1L &&
          !is.na(op$input_element) &&
          nzchar(op$input_element)
      ) {
        op$input_element
      } else {
        op$name
      }
      # Reuse parsed type definitions cached on self$factory$types instead of
      # reparsing the WSDL schema on every argument.
      types <- self$factory$types
      op_input_key <- soap_first_nonempty(op$input_element_qname, input_elem)
      op_input_type <- soap_lookup_op_element_type(types, op_input_key, fallback_name = input_elem)

      op_tns <- if (
        !is.null(op_input_type$target_namespace) &&
          length(op_input_type$target_namespace) == 1L &&
          !is.na(op_input_type$target_namespace) &&
          nzchar(op_input_type$target_namespace)
      ) {
        op_input_type$target_namespace
      } else {
        self$target_namespace
      }
      op_node <- xml2::xml_add_child(body, input_elem)
      xml2::xml_attr(op_node, "xmlns") <- op_tns

      if (!is.null(op_input_type) && identical(op_input_type$kind, "complex") && length(args) > 0L) {
        valid_args <- names(op_input_type$elements) %||% character(0)
        arg_names <- names(args)
        if (is.null(arg_names) || any(!nzchar(arg_names))) {
          valid_str <- if (length(valid_args) > 0L) paste(valid_args, collapse = ", ") else "(none)"
          soap_abort_type(
            soap_escape_cli_braces(c(
              sprintf("All arguments to '%s' must be named.", op$name),
              "i" = paste0("Valid arguments: ", valid_str)
            )),
            call = parent.frame()
          )
        }
        unknown_args <- setdiff(arg_names, valid_args)
        if (length(unknown_args) > 0L) {
          valid_str <- if (length(valid_args) > 0L) paste(valid_args, collapse = ", ") else "(none)"
          unknown_str <- paste(sprintf("'%s'", unknown_args), collapse = ", ")
          soap_abort_type(
            soap_escape_cli_braces(c(
              sprintf("Unknown argument(s) %s for operation '%s'.", unknown_str, op$name),
              "i" = paste0("Valid arguments: ", valid_str)
            )),
            call = parent.frame()
          )
        }
      }

      for (arg_name in names(args)) {
        arg_elem_def <- if (!is.null(op_input_type$elements)) op_input_type$elements[[arg_name]] else NULL
        coerce_type <- if (!is.null(arg_elem_def$type_qname) && nzchar(arg_elem_def$type_qname)) {
          arg_elem_def$type_qname
        } else if (!is.null(arg_elem_def$type) && nzchar(arg_elem_def$type)) {
          arg_elem_def$type
        } else {
          arg_name
        }
        args[[arg_name]] <- private$coerce_list_arg(args[[arg_name]], coerce_type, elem_def = arg_elem_def)

        # Validate enums against cached schema type definitions.
        # Prefer the operation input element's declared QName type, falling back to a top-level type matching arg_name.
        enum_cand <- if (
          !is.null(arg_elem_def$type) &&
            length(arg_elem_def$type) == 1L &&
            !is.na(arg_elem_def$type) &&
            nzchar(arg_elem_def$type)
        ) {
          soap_resolve_candidate(
            soap_first_nonempty(arg_elem_def$type_qname, arg_elem_def$type),
            schema = types,
            domain = "types_first"
          )
        } else {
          soap_resolve_candidate(arg_name, schema = types, domain = "types_first")
        }
        enum_type_def <- if (!is.null(enum_cand)) enum_cand$def else NULL

        if (
          !is.null(enum_type_def) &&
            enum_type_def$kind == "simple" &&
            !is.null(enum_type_def$values)
        ) {
          soap_validate_enum(args[[arg_name]], enum_type_def$values, arg_name, call = parent.frame())
        }

        self$serializer$serialize(op_node, arg_name, args[[arg_name]], elem_def = arg_elem_def)
      }

      # Make Request
      action <- if (is.null(op$action) || length(op$action) != 1L || is.na(op$action)) "" else op$action
      body_xml <- as.character(envelope)
      if (isTRUE(self$verbose)) {
        soap_log_request(
          soap_version = soap_version,
          endpoint = self$port_def$location,
          action = action,
          body_xml = body_xml
        )
      }

      req <- soap_build_request(
        url = self$port_def$location,
        action = action,
        soap_version = soap_version,
        body_xml = body_xml,
        config = self$config,
        cookie_path = self$cookie_file,
        call = parent.frame()
      )
      req_headers <- unclass(req$headers)
      attr(req_headers, "redact") <- NULL

      self$last_response <- NULL
      self$last_request <- list(
        url = req$url,
        action = action,
        soap_version = soap_version,
        headers = req_headers,
        body = body_xml
      )

      response <- self$transport(req)

      parsed_xml <- tryCatch(self$serializer$deserialize_response(response), error = function(e) NULL)
      self$last_response <- list(
        response = response,
        xml = parsed_xml
      )

      # Check for SOAP Fault
      self$handle_fault(response, doc = parsed_xml, call = parent.frame())

      # Parse Response
      content <- if (!is.null(parsed_xml)) {
        parsed_xml
      } else {
        self$serializer$deserialize_response(response, call = parent.frame())
      }
      if (isTRUE(self$verbose)) {
        soap_log_response(soap_version = soap_version, response = response, content = content)
      }

      soap_extract_response_object(
        content = content,
        schema = self$factory$types,
        deserialize_fn = function(node, type_name) self$factory$deserialize(node, type_name),
        output_element = soap_first_nonempty(op$output_element_qname, op$output_element)
      )
    },
    #' @description
    #' Handle SOAP Faults.
    #' @param response An \code{httr2_response} object.
    #' @param doc Optional pre-parsed \code{xml_document} to reuse for fault inspection.
    #' @param call Execution environment used for error call attribution.
    handle_fault = function(response, doc = NULL, call = parent.frame()) {
      soap_handle_fault(
        response = response,
        doc = doc,
        deserialize_fn = function(r) self$serializer$deserialize_response(r),
        call = call
      )
    },

    #' @description
    #' Print a concise summary of the Client.
    #' @param ... Additional arguments (unused).
    #' @return Invisibly returns \code{self}.
    print = function(...) {
      soap_print_client_summary(
        url = self$port_def$location,
        soap_version = self$port_def$soap_version %||% "1.1",
        headers_count = length(self$headers),
        operations = self$operations,
        schema = self$factory$types,
        title = "<soapr::Client>"
      )
      invisible(self)
    },

    #' @description
    #' Describe a SOAP operation.
    #' @param name Operation name to inspect.
    #' @return Invisibly returns the structured operation description list.
    describe_operation = function(name) {
      op <- self$operations[[name]]
      soap_describe_operation(name, op, self$factory$types)
    }
  ),
  private = list(
    owns_cookie_file = FALSE,
    finalize = function() {
      if (isTRUE(private$owns_cookie_file)) {
        soap_clear_cookie_jar(self$cookie_file)
      }
    },
    resolve_complex_type = function(type_name) {
      types <- self$factory$types
      cur <- type_name
      visited <- character(0)
      while (!is.null(cur) && length(cur) == 1L && !is.na(cur) && nzchar(cur) && !cur %in% visited) {
        visited <- c(visited, cur)
        cand <- soap_resolve_candidate(cur, schema = types, domain = "types_first")
        if (is.null(cand)) {
          return(NULL)
        }
        tdef <- cand$def
        if (identical(tdef$kind, "complex")) {
          return(cand$key)
        }
        next_target <- soap_first_nonempty(tdef$type_qname, tdef$type)
        if (identical(tdef$kind, "element") && soap_is_nonempty_scalar(next_target)) {
          cur <- next_target
        } else {
          return(NULL)
        }
      }
      NULL
    },

    coerce_list_arg = function(val, type_name, elem_def = NULL) {
      if (is.null(val) || !is.list(val) || inherits(val, "soap_object") || soap_is_nil(val)) {
        return(val)
      }
      resolved_type <- private$resolve_complex_type(type_name)
      if (is.null(resolved_type)) {
        return(val)
      }
      val_names <- names(val)
      is_unnamed <- is.null(val_names) || all(!nzchar(val_names))
      is_unbounded <- !is.null(elem_def) &&
        !is.null(elem_def$maxOccurs) &&
        !is.na(elem_def$maxOccurs) &&
        identical(elem_def$maxOccurs, "unbounded")

      if (is_unnamed && (length(val) > 0L || is_unbounded)) {
        return(lapply(val, function(item) private$coerce_list_arg(item, resolved_type)))
      }

      resolved_cand <- soap_resolve_candidate(resolved_type, schema = self$factory$types, domain = "types_first")
      tdef <- if (!is.null(resolved_cand)) resolved_cand$def else NULL
      if (!is.null(tdef$elements)) {
        for (field_name in intersect(names(val), names(tdef$elements))) {
          field_def <- tdef$elements[[field_name]]
          field_target <- soap_first_nonempty(field_def$type_qname, field_def$type)
          if (soap_is_nonempty_scalar(field_target)) {
            val[[field_name]] <- private$coerce_list_arg(
              val[[field_name]],
              field_target,
              elem_def = field_def
            )
          }
        }
      }
      self$factory$from_list(val, resolved_type)
    }
  )
)
