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
    #' @field unsupported Character vector of detected unsupported WSDL/XSD constructs.
    unsupported = character(0),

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
      self$detect_unsupported()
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
    #' Detect the protocol version ("1.1", "1.2", or "http" for non-SOAP HTTP
    #' bindings) for a binding.
    #' @param binding_name The name of the binding.
    #' @return Character string "1.1", "1.2", or "http".
    get_binding_soap_version = function(binding_name) {
      binding <- private$find_node_by_name("//wsdl:binding", binding_name)
      if (is_xml_missing(binding)) {
        return("1.1")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./soap12:binding", self$ns))) {
        return("1.2")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./soap:binding", self$ns))) {
        return("1.1")
      }
      if (!is_xml_missing(xml2::xml_find_first(binding, "./http:binding", self$ns))) {
        return("http")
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

      if (!is.null(location) && grepl(":443(/|$)", location) && grepl("^http:", location)) {
        location <- sub("^http:", "https:", location)
      }
      location
    },

    #' @description
    #' Get a list of operations for a binding.
    #' @param binding_name The name of the binding.
    #' @return A list of operations.
    get_operations = function(binding_name) {
      binding <- private$find_node_by_name("//wsdl:binding", binding_name)
      if (is_xml_missing(binding)) {
        soap_abort_wsdl("Binding {.val {binding_name}} not found in WSDL.")
      }

      binding_style_node <- xml2::xml_find_first(binding, "./soap:binding | ./soap12:binding", self$ns)
      binding_style <- if (!is_xml_missing(binding_style_node)) {
        st <- xml2::xml_attr(binding_style_node, "style")
        if (!is.na(st) && nzchar(st)) tolower(trimws(st)) else "document"
      } else {
        "document"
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
        op_style <- if (!is_xml_missing(soap_op)) {
          st <- xml2::xml_attr(soap_op, "style")
          if (!is.na(st) && nzchar(st)) tolower(trimws(st)) else binding_style
        } else {
          binding_style
        }
        body_node <- xml2::xml_find_first(op, "./wsdl:input/soap:body | ./wsdl:input/soap12:body", self$ns)
        op_use <- if (!is_xml_missing(body_node)) {
          u <- xml2::xml_attr(body_node, "use")
          if (!is.na(u) && nzchar(u)) tolower(trimws(u)) else "literal"
        } else {
          "literal"
        }
        ops_meta[[name]] <- list(action = action, style = op_style, use = op_use)
      }

      port_type <- private$find_node_by_name("//wsdl:portType", port_type_name)
      if (is_xml_missing(port_type)) {
        soap_abort_wsdl("PortType {.val {port_type_name}} not found in WSDL.")
      }

      pt_ops <- xml2::xml_find_all(port_type, "./wsdl:operation", self$ns)
      seen_ops <- character(0)
      ops <- list()
      for (op_node in pt_ops) {
        op_name <- xml2::xml_attr(op_node, "name")
        if (is.na(op_name) || !nzchar(op_name) || op_name %in% seen_ops) {
          next
        }
        seen_ops <- c(seen_ops, op_name)
        input <- xml2::xml_find_first(op_node, "./wsdl:input", self$ns)
        output <- xml2::xml_find_first(op_node, "./wsdl:output", self$ns)

        input_msg <- self$strip_ns(xml2::xml_attr(input, "message"))
        output_msg <- self$strip_ns(xml2::xml_attr(output, "message"))

        resolve_msg_part_element <- function(msg_name) {
          if (is.na(msg_name) || !nzchar(msg_name)) {
            return(list(local = NULL, qname = NULL))
          }
          msg_node <- private$find_node_by_name("//wsdl:message", msg_name)
          if (is_xml_missing(msg_node)) {
            soap_abort_wsdl("Message {.val {msg_name}} not found in WSDL.")
          }
          part <- private$find_node_by_name("./wsdl:part", "parameters", root = msg_node)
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
        meta <- ops_meta[[op_name]]

        ops[[op_name]] <- list(
          name = op_name,
          action = if (!is.null(meta)) meta$action else "",
          style = if (!is.null(meta)) meta$style else binding_style,
          use = if (!is.null(meta)) meta$use else "literal",
          input_message = input_msg,
          input_element = in_part$local,
          input_element_qname = in_part$qname,
          output_message = output_msg,
          output_element = out_part$local,
          output_element_qname = out_part$qname,
          documentation = self$parse_documentation(op_node)
        )
      }

      if (length(ops) == 0) {
        soap_abort_wsdl("No operations found for PortType {.val {port_type_name}}.")
      }

      ops
    },

    #' @description
    #' Detect unsupported WSDL and XSD constructs and emit a single warning if any are found.
    #' @return Character vector of detected unsupported constructs.
    detect_unsupported = function() {
      items <- character(0)

      # 1. WSDL bindings: rpc style, encoded use, soap:header (skip non-SOAP http:binding)
      bindings <- xml2::xml_find_all(self$doc, "//wsdl:binding", self$ns)
      soap_port_types <- character(0)
      for (b in bindings) {
        b_name <- xml2::xml_attr(b, "name")
        b_label <- if (!is.na(b_name) && nzchar(b_name)) b_name else "(unnamed)"
        if (
          !is_xml_missing(xml2::xml_find_first(b, "./http:binding", self$ns)) &&
            is_xml_missing(xml2::xml_find_first(b, "./soap:binding | ./soap12:binding", self$ns))
        ) {
          next
        }
        pt_ref <- self$strip_ns(xml2::xml_attr(b, "type"))
        if (!is.na(pt_ref) && nzchar(pt_ref)) {
          soap_port_types <- c(soap_port_types, pt_ref)
        }
        sb <- xml2::xml_find_first(b, "./soap:binding | ./soap12:binding", self$ns)
        b_style <- if (!is_xml_missing(sb)) tolower(trimws(xml2::xml_attr(sb, "style"))) else NA_character_
        has_rpc_op <- any(tolower(trimws(xml2::xml_attr(
          xml2::xml_find_all(b, "./wsdl:operation/soap:operation | ./wsdl:operation/soap12:operation", self$ns),
          "style"
        ))) == "rpc", na.rm = TRUE)
        if (identical(b_style, "rpc") || has_rpc_op) {
          items <- c(items, sprintf("rpc binding '%s'", b_label))
        }
        bodies <- xml2::xml_find_all(b, "./wsdl:operation/*/soap:body | ./wsdl:operation/*/soap12:body", self$ns)
        if (any(tolower(trimws(xml2::xml_attr(bodies, "use"))) == "encoded", na.rm = TRUE)) {
          items <- c(items, sprintf("encoded soap:body in binding '%s'", b_label))
        }
        hdrs <- xml2::xml_find_all(b, "./wsdl:operation/*/soap:header | ./wsdl:operation/*/soap12:header", self$ns)
        if (length(hdrs) > 0L) {
          items <- c(items, sprintf("soap:header in binding '%s'", b_label))
        }
      }

      # 2. WSDL portTypes: overloaded operations & referenced SOAP message parts
      port_types <- xml2::xml_find_all(self$doc, "//wsdl:portType", self$ns)
      soap_msg_names <- character(0)
      for (pt in port_types) {
        pt_name <- xml2::xml_attr(pt, "name")
        op_nodes <- xml2::xml_find_all(pt, "./wsdl:operation", self$ns)
        op_names <- xml2::xml_attr(op_nodes, "name")
        dups <- unique(op_names[duplicated(op_names) & !is.na(op_names)])
        for (d in dups) {
          items <- c(items, sprintf("overloaded operation '%s' in portType '%s'", d, pt_name))
        }
        if (pt_name %in% soap_port_types) {
          io_nodes <- xml2::xml_find_all(pt, "./wsdl:operation/wsdl:input | ./wsdl:operation/wsdl:output", self$ns)
          for (io in io_nodes) {
            msg_ref <- self$strip_ns(xml2::xml_attr(io, "message"))
            if (!is.na(msg_ref) && nzchar(msg_ref)) {
              soap_msg_names <- c(soap_msg_names, msg_ref)
            }
          }
        }
      }

      # 3. WSDL messages referenced by SOAP bindings: type= parts without element=
      for (m_name in unique(soap_msg_names)) {
        m <- private$find_node_by_name("//wsdl:message", m_name)
        if (is_xml_missing(m)) {
          next
        }
        parts <- xml2::xml_find_all(m, "./wsdl:part", self$ns)
        for (p in parts) {
          p_elem <- xml2::xml_attr(p, "element")
          p_type <- xml2::xml_attr(p, "type")
          if ((is.na(p_elem) || !nzchar(p_elem)) && !is.na(p_type) && nzchar(p_type)) {
            p_name <- xml2::xml_attr(p, "name")
            items <- c(items, sprintf("type= message part '%s' in message '%s'", p_name, m_name))
          }
        }
      }

      # 4. XSD schemas: attributeGroup, group, any, anyAttribute, substitutionGroup/abstract, union
      for (entry in self$schemas) {
        s_node <- entry$node
        s_ns <- entry$ns
        s_label <- if (soap_is_nonempty_scalar(entry$target_namespace)) {
          entry$target_namespace
        } else {
          "(no targetNamespace)"
        }
        if (length(xml2::xml_find_all(s_node, ".//xsd:attributeGroup", s_ns)) > 0L) {
          items <- c(items, sprintf("xsd:attributeGroup in schema '%s'", s_label))
        }
        if (length(xml2::xml_find_all(s_node, ".//xsd:group", s_ns)) > 0L) {
          items <- c(items, sprintf("xsd:group in schema '%s'", s_label))
        }
        if (length(xml2::xml_find_all(s_node, ".//xsd:any", s_ns)) > 0L) {
          items <- c(items, sprintf("xsd:any in schema '%s'", s_label))
        }
        if (length(xml2::xml_find_all(s_node, ".//xsd:anyAttribute", s_ns)) > 0L) {
          items <- c(items, sprintf("xsd:anyAttribute in schema '%s'", s_label))
        }
        if (
          length(xml2::xml_find_all(s_node, ".//*[@substitutionGroup]", s_ns)) > 0L ||
            length(xml2::xml_find_all(s_node, ".//*[@abstract='true']", s_ns)) > 0L
        ) {
          items <- c(items, sprintf("xsd:substitutionGroup/abstract in schema '%s'", s_label))
        }
        if (length(xml2::xml_find_all(s_node, ".//xsd:union", s_ns)) > 0L) {
          items <- c(items, sprintf("xsd:union in schema '%s'", s_label))
        }
      }

      self$unsupported <- unique(items)
      if (length(self$unsupported) > 0L) {
        bullets <- stats::setNames(self$unsupported, rep("!", length(self$unsupported)))
        cli::cli_warn(
          soap_escape_cli_braces(c(
            sprintf(
              "WSDL/XSD contains %d unsupported construct(s) that may not behave as expected:",
              length(self$unsupported)
            ),
            bullets
          )),
          class = "soapr_unsupported_warning"
        )
      }
      self$unsupported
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
  ),
  private = list(
    find_node_by_name = function(xpath_all, target_name, root = self$doc) {
      if (is.null(target_name) || length(target_name) != 1L || is.na(target_name) || !nzchar(target_name)) {
        return(xml2::xml_missing())
      }
      nodes <- xml2::xml_find_all(root, xpath_all, self$ns)
      if (length(nodes) == 0L) {
        return(xml2::xml_missing())
      }
      node_names <- xml2::xml_attr(nodes, "name")
      idx <- which(!is.na(node_names) & node_names == target_name)
      if (length(idx) == 0L) {
        return(xml2::xml_missing())
      }
      nodes[[idx[[1L]]]]
    }
  )
)
