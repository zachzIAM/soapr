#' WSDL Parser
#'
#' Parses a WSDL 1.1 file or URL along with inline, imported (\code{<xsd:import>}),
#' and included (\code{<xsd:include>}) XML Schemas to extract services, ports,
#' bindings, operations (including \code{input_element} and \code{output_element}
#' QNames), and a namespace-qualified schema registry.
#'
#' @details
#' Internally, schemas are indexed by expanded QName (\code{"{targetNamespace}localName"})
#' with named complex/simple types separated from global element declarations in
#' \code{get_schema_registry()}. Unambiguous local names continue to resolve directly in
#' \code{get_type_definitions()}, while identically named definitions in distinct
#' namespaces remain addressable by QName without overwriting each other.
#'
#' @examples
#' tmp <- tempfile(fileext = ".wsdl")
#' writeLines(c(
#'   '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"',
#'   '             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
#'   '             xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
#'   '             xmlns:tns="urn:orders" xmlns:bill="urn:billing" xmlns:ship="urn:shipping"',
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
#' parser <- WSDLParser$new(tmp)
#' reg <- parser$get_schema_registry()
#' names(reg$types)
#' unlink(tmp)
#'
#' @export
WSDLParser <- R6::R6Class(
  "WSDLParser",
  public = list(
    #' @field doc The parsed XML document.
    doc = NULL,
    #' @field ns The namespace definitions.
    ns = NULL,
    #' @field source The original WSDL file path or URL.
    source = NULL,
    #' @field schemas Per-schema metadata discovered across inline, imported, and included schemas.
    schemas = list(),
    #' @field schema_loader Optional custom loader function(uri) for resolving external schemas.
    schema_loader = NULL,
    #' @field config Optional httr2 request modifier function or configuration list.
    config = NULL,
    #' @field fetcher Optional transport function taking an httr2_request for remote WSDLs/XSDs.
    fetcher = NULL,
    #' @field cache_dir Optional directory path for caching fetched remote WSDL/XSD files.
    cache_dir = NULL,
    #' @field cache_ttl Maximum cache age in seconds before remote entries are re-fetched.
    cache_ttl = Inf,
    #' @field force_refresh Logical, whether to bypass existing disk cache entries on this parse.
    force_refresh = FALSE,
    #' @field verbose Logical, whether to emit diagnostic messages during WSDL loading.
    verbose = FALSE,
    #' @field element_form_default The elementFormDefault value (qualified/unqualified).
    element_form_default = "unqualified",
    #' @field attribute_form_default The attributeFormDefault value (qualified/unqualified).
    attribute_form_default = "unqualified",

    #' @description
    #' Initialize the WSDLParser.
    #' @param path_or_url Path or URL to the WSDL file.
    #' @param schema_loader Optional function taking a URI/path and returning an xml_document or XML string.
    #' @param config Optional \code{httr2} request modifier function or configuration list
    #'   used when fetching remote WSDLs and external XSD schemas.
    #' @param fetcher Optional transport function taking an \code{httr2_request} and returning an
    #'   \code{httr2_response} (or an \code{xml_document} / XML string); defaults to
    #'   \code{httr2::req_perform}.
    #' @param cache_dir Optional directory path for caching fetched remote WSDL and XSD documents
    #'   on disk keyed by URL, \code{TRUE} to use \code{tools::R_user_dir("soapr", which = "cache")},
    #'   or \code{NULL} / \code{FALSE} to disable caching (default: \code{NULL}).
    #' @param cache_ttl Maximum cache entry age in seconds before re-fetching (must be positive
    #'   numeric or \code{Inf}; default: \code{Inf}).
    #' @param force_refresh Logical; if \code{TRUE}, bypass existing disk cache entries during this
    #'   parse and overwrite them with freshly fetched XML (default: \code{FALSE}).
    #' @param verbose Logical; if \code{TRUE} and disk caching is active, log cache hits and fetches
    #'   via \code{cli::cli_inform()} (default: \code{FALSE}).
    initialize = function(path_or_url,
                          schema_loader = NULL,
                          config = NULL,
                          fetcher = NULL,
                          cache_dir = NULL,
                          cache_ttl = Inf,
                          force_refresh = FALSE,
                          verbose = FALSE) {
      if (!is.null(schema_loader) && !is.function(schema_loader)) {
        soap_abort("{.arg schema_loader} must be {.code NULL} or a function.")
      }
      if (!is.null(config) && !is.function(config) && !is.list(config)) {
        soap_abort("{.arg config} must be {.code NULL}, a function, or a list.")
      }
      if (!is.null(fetcher) && !is.function(fetcher)) {
        soap_abort("{.arg fetcher} must be {.code NULL} or a function.")
      }
      cache_dir <- wsdl_normalize_cache_dir(cache_dir)
      if (!is.numeric(cache_ttl) || length(cache_ttl) != 1L || is.na(cache_ttl) || cache_ttl <= 0) {
        soap_abort("{.arg cache_ttl} must be a single positive number or {.code Inf}.")
      }
      if (!is.logical(force_refresh) || length(force_refresh) != 1L || is.na(force_refresh)) {
        soap_abort("{.arg force_refresh} must be {.code TRUE} or {.code FALSE}.")
      }
      if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
        soap_abort("{.arg verbose} must be {.code TRUE} or {.code FALSE}.")
      }

      if (wsdl_is_remote_url(path_or_url)) {
        path_or_url <- trimws(as.character(path_or_url))
      }

      self$source <- path_or_url
      self$schema_loader <- schema_loader
      self$config <- config
      self$fetcher <- fetcher
      self$cache_dir <- cache_dir
      self$cache_ttl <- cache_ttl
      self$force_refresh <- force_refresh
      self$verbose <- verbose
      self$doc <- wsdl_fetch_wsdl_doc(
        path_or_url,
        schema_loader = schema_loader,
        config = config,
        fetcher = fetcher,
        cache_dir = cache_dir,
        cache_ttl = cache_ttl,
        force_refresh = force_refresh,
        verbose = verbose
      )
      self$ns <- self$extend_namespace(xml2::xml_ns(self$doc))
      self$get_target_namespace()
      self$schemas <- xsd_collect_schemas(
        doc = self$doc,
        ns = self$ns,
        source = self$source,
        schema_loader = self$schema_loader,
        config = self$config,
        fetcher = self$fetcher,
        cache_dir = self$cache_dir,
        cache_ttl = self$cache_ttl,
        force_refresh = self$force_refresh,
        verbose = self$verbose
      )
      self$parse_schema_defaults()
    },

    #' @description
    #' Add standard namespaces if not present. We create a new vector combining document namespace
    #' and standard ones, prioritizing the document's namespace but ensure standard prefixes exist.
    #' @param ns namespace node of WSDL document (e.g. obtained with `xml2::xml_ns`)
    extend_namespace = function(ns) {
      wsdl_extend_namespace(ns)
    },

    #' @description
    #' Get the target namespace of the WSDL.
    #' @return The target namespace URI.
    get_target_namespace = function() {
      tns <- xml2::xml_attr(self$doc, "targetNamespace")
      if (is.na(tns)) {
        soap_abort_wsdl("{.code targetNamespace} attribute missing from WSDL definitions.")
      }
      tns
    },

    #' @description
    #' Parse schema defaults (elementFormDefault, attributeFormDefault) from the WSDL schemas.
    parse_schema_defaults = function() {
      if (length(self$schemas) == 0L) {
        self$element_form_default <- "unqualified"
        self$attribute_form_default <- "unqualified"
        return(invisible(NULL))
      }
      defaults <- xsd_parse_schema_defaults(self$schemas, self$get_target_namespace())
      self$element_form_default <- defaults$element_form_default
      self$attribute_form_default <- defaults$attribute_form_default
      invisible(NULL)
    },

    #' @description
    #' Get metadata for all discovered schemas (inline, imported, and included).
    #' @return A list of schema metadata records with `target_namespace`,
    #'   `element_form_default`, `attribute_form_default`, `source`, and `kind`.
    get_schemas = function() {
      xsd_format_schemas_meta(self$schemas)
    },

    #' @description
    #' Get a list of services defined in the WSDL.
    #' @return A list of services.
    get_services = function() {
      services <- xml2::xml_find_all(self$doc, "//wsdl:service", self$ns)
      res <- purrr::map(services, function(svc) {
        list(
          name = xml2::xml_attr(svc, "name"),
          ports = self$get_ports(svc)
        )
      })
      if (length(res) > 0) {
        res <- purrr::set_names(res, purrr::map_chr(res, "name"))
      }
      res
    },

    #' @description
    #' Get a list of ports for a service.
    #' @param service_node The service xml_node.
    #' @return A list of ports.
    get_ports = function(service_node) {
      ports <- xml2::xml_find_all(service_node, "./wsdl:port", self$ns)
      res <- purrr::map(ports, function(port) {
        binding_name <- self$strip_ns(xml2::xml_attr(port, "binding"))
        soap_version <- self$get_binding_soap_version(binding_name)
        if (
          identical(soap_version, "1.1") &&
            is_xml_missing(xml2::xml_find_first(port, ".//soap:address", self$ns)) &&
            !is_xml_missing(xml2::xml_find_first(port, ".//soap12:address", self$ns))
        ) {
          soap_version <- "1.2"
        }
        list(
          name = xml2::xml_attr(port, "name"),
          binding = binding_name,
          soap_version = soap_version,
          location = self$get_port_location(port),
          operations = self$get_operations(binding_name)
        )
      })
      if (length(res) > 0) {
        res <- purrr::set_names(res, purrr::map_chr(res, "name"))
      }
      res
    },

    #' @description
    #' Detect the SOAP protocol version ("1.1" or "1.2") for a binding.
    #' @param binding_name The name of the binding.
    #' @return Character string "1.1" or "1.2".
    get_binding_soap_version = function(binding_name) {
      xpath <- sprintf("//wsdl:binding[@name='%s']", binding_name)
      binding <- xml2::xml_find_first(self$doc, xpath, self$ns)
      if (is_xml_missing(binding)) {
        return("1.1")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./soap12:binding", self$ns))) {
        return("1.2")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./soap:binding", self$ns))) {
        return("1.1")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./wsdl:operation/soap12:operation", self$ns))) {
        return("1.2")
      }
      "1.1"
    },

    #' @description
    #' Get the location of a service port.
    #' @param port_node The port xml_node.
    #' @return A list of ports.
    get_port_location = function(port_node) {
      address_node <- xml2::xml_find_first(port_node, ".//soap:address", self$ns)
      if (is_xml_missing(address_node)) {
        address_node <- xml2::xml_find_first(port_node, ".//soap12:address", self$ns)
      }
      if (is_xml_missing(address_node)) {
        address_node <- xml2::xml_find_first(port_node, ".//http:address", self$ns)
      }
      location <- if (!is.na(address_node)) {
        xml2::xml_attr(address_node, "location")
      } else {
        NULL
      }

      if (!is.null(location) && grepl(":443", location) && grepl("^http:", location)) {
        location <- sub("^http:", "https:", location)
      }
      location
    },

    #' @description
    #' Get a list of operations for a binding.
    #' @param binding_name The name of the binding.
    #' @return A list of operations.
    get_operations = function(binding_name) {
      xpath <- sprintf("//wsdl:binding[@name='%s']", binding_name)
      binding <- xml2::xml_find_first(self$doc, xpath, self$ns)
      if (is_xml_missing(binding)) {
        soap_abort_wsdl("Binding {.val {binding_name}} not found in WSDL.")
      }

      port_type_name <- self$strip_ns(xml2::xml_attr(binding, "type"))
      binding_ops <- xml2::xml_find_all(binding, "./wsdl:operation", self$ns)
      ops_meta <- list()
      for (op in binding_ops) {
        name <- xml2::xml_attr(op, "name")
        soap_op <- xml2::xml_find_first(op, "./soap:operation", self$ns)
        if (is_xml_missing(soap_op)) {
          soap_op <- xml2::xml_find_first(op, "./soap12:operation", self$ns)
        }
        action <- if (!is_xml_missing(soap_op)) {
          raw_action <- xml2::xml_attr(soap_op, "soapAction")
          if (is.na(raw_action)) "" else raw_action
        } else {
          ""
        }
        ops_meta[[name]] <- list(action = action)
      }

      pt_xpath <- sprintf("//wsdl:portType[@name='%s']", port_type_name)
      port_type <- xml2::xml_find_first(self$doc, pt_xpath, self$ns)
      if (is_xml_missing(port_type)) {
        soap_abort_wsdl("PortType {.val {port_type_name}} not found in WSDL.")
      }

      pt_ops <- xml2::xml_find_all(port_type, "./wsdl:operation", self$ns)
      ops <- purrr::map(pt_ops, function(op_node) {
        op_name <- xml2::xml_attr(op_node, "name")
        input <- xml2::xml_find_first(op_node, "./wsdl:input", self$ns)
        output <- xml2::xml_find_first(op_node, "./wsdl:output", self$ns)

        input_msg <- self$strip_ns(xml2::xml_attr(input, "message"))
        output_msg <- self$strip_ns(xml2::xml_attr(output, "message"))

        resolve_msg_part_element <- function(msg_name) {
          if (is.na(msg_name) || !nzchar(msg_name)) {
            return(list(local = NULL, qname = NULL))
          }
          msg_xpath <- sprintf("//wsdl:message[@name='%s']", msg_name)
          msg_node <- xml2::xml_find_first(self$doc, msg_xpath, self$ns)
          if (is_xml_missing(msg_node)) {
            soap_abort_wsdl("Message {.val {msg_name}} not found in WSDL.")
          }
          part <- xml2::xml_find_first(msg_node, "./wsdl:part[@name='parameters']", self$ns)
          if (is_xml_missing(part)) {
            part <- xml2::xml_find_first(msg_node, "./wsdl:part", self$ns)
          }
          if (is_xml_missing(part)) {
            return(list(local = NULL, qname = NULL))
          }
          q <- soap_resolve_xml_qname(xml2::xml_attr(part, "element"), node = part, schema_ns = self$ns)
          if (is.null(q)) {
            return(list(local = NULL, qname = NULL))
          }
          list(local = q$local, qname = q$qname)
        }

        in_part <- resolve_msg_part_element(input_msg)
        out_part <- resolve_msg_part_element(output_msg)

        list(
          name = op_name,
          action = ops_meta[[op_name]]$action,
          input_message = input_msg,
          input_element = in_part$local,
          input_element_qname = in_part$qname,
          output_message = output_msg,
          output_element = out_part$local,
          output_element_qname = out_part$qname,
          documentation = self$parse_documentation(op_node)
        )
      })

      if (length(ops) == 0) {
        soap_abort_wsdl("No operations found for PortType {.val {port_type_name}}.")
      }

      purrr::set_names(ops, purrr::map_chr(ops, "name"))
    },

    #' @description
    #' Get the namespace-qualified schema registry separating named types and global elements.
    #' @return A \code{soapr_schema_registry} list with \code{types}, \code{elements},
    #'   \code{namespaces}, and \code{prefix_collisions}.
    get_schema_registry = function() {
      if (length(self$schemas) == 0L) {
        return(soap_as_registry(NULL))
      }
      self$parse_schema_defaults()
      xsd_parse_schema_registry(self$schemas, doc_ns = self$ns)
    },

    #' @description
    #' Get all type definitions across all WSDL, imported, and included schemas.
    #' @return A list of type definitions (with an attached \code{soapr_registry} attribute).
    get_type_definitions = function() {
      if (length(self$schemas) == 0L) {
        return(list())
      }
      self$parse_schema_defaults()
      xsd_get_type_definitions(self$schemas, doc_ns = self$ns)
    },

    #' @description
    #' Parse a complexType node.
    #' @param node The complexType xml_node.
    #' @param schema_ns Namespace vector to use for XPath queries on this schema.
    #' @param type_name Optional enclosing type name for scoping inline anonymous subtypes.
    #' @param visited Visited base type names to prevent inheritance cycles.
    #' @param nested_collector Optional environment collecting inline anonymous subtypes.
    #' @param schema_meta Optional schema metadata list (`target_namespace`,
    #'   `element_form_default`, `attribute_form_default`).
    #' @return A list representing the complex type.
    parse_complex_type = function(
      node,
      schema_ns = self$ns,
      type_name = NULL,
      visited = character(0),
      nested_collector = NULL,
      schema_meta = NULL
    ) {
      xsd_parse_complex_type(
        node = node,
        schemas = self$schemas,
        schema_ns = schema_ns,
        type_name = type_name,
        visited = visited,
        nested_collector = nested_collector,
        schema_meta = schema_meta
      )
    },

    #' @description
    #' Parse a simpleType node.
    #' @param node The simpleType xml_node.
    #' @param schema_ns Namespace vector to use for XPath queries on this schema.
    #' @param schema_meta Optional schema metadata list.
    #' @return A list representing the simple type.
    parse_simple_type = function(node, schema_ns = self$ns, schema_meta = NULL) {
      xsd_parse_simple_type(node, schema_ns = schema_ns, schema_meta = schema_meta)
    },

    #' @description
    #' Strip namespace prefix from a string.
    #' @param str The string to strip.
    #' @return The string without the namespace prefix.
    strip_ns = function(str) {
      wsdl_strip_ns(str)
    },

    #' @description
    #' Parse documentation from a node.
    #' @param node The xml_node.
    #' @param schema_ns Namespace vector to use for XPath queries on this schema.
    #' @return The documentation text, or NULL.
    parse_documentation = function(node, schema_ns = self$ns) {
      wsdl_parse_documentation(node, schema_ns = schema_ns)
    }
  )
)
