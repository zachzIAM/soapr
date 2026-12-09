#' Service Class
#'
#' Coordinates WSDL parsing, port selection, schema inspection, and the
#' \code{\link{Factory}} and \code{\link{Client}} for a SOAP service.
#'
#' @details
#' For multi-namespace WSDLs, use \code{svc$list_namespaces()} or
#' \code{print(svc$factory)} to inspect discovered namespaces and types,
#' \code{svc$describe_type("Order")} for unique types, or
#' \code{svc$describe_type("Header", ns = "urn:billing")} /
#' \code{svc$describe_type("{urn:billing}Header")} for colliding names.
#'
#' @examples
#' tmp <- tempfile(fileext = ".wsdl")
#' writeLines(c(
#'   '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"',
#'   '             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
#'   '             xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
#'   '             xmlns:tns="urn:orders" targetNamespace="urn:orders">',
#'   '  <types><xsd:schema targetNamespace="urn:orders">',
#'   '    <xsd:complexType name="Order"><xsd:sequence>',
#'   '      <xsd:element name="Id" type="xsd:string"/>',
#'   '    </xsd:sequence></xsd:complexType>',
#'   '    <xsd:element name="GetOrder"><xsd:complexType><xsd:sequence>',
#'   '      <xsd:element name="Id" type="xsd:string"/>',
#'   '    </xsd:sequence></xsd:complexType></xsd:element>',
#'   '  </xsd:schema></types>',
#'   '  <message name="In"><part name="parameters" element="tns:GetOrder"/></message>',
#'   '  <portType name="PT"><operation name="GetOrder">',
#'   '    <input message="tns:In"/>',
#'   '  </operation></portType>',
#'   '  <binding name="B" type="tns:PT">',
#'   '    <soap:binding style="document" transport="http://schemas.xmlsoap.org/soap/http"/>',
#'   '    <operation name="GetOrder"><soap:operation soapAction="urn:GetOrder"/></operation>',
#'   '  </binding>',
#'   '  <service name="S"><port name="P" binding="tns:B">',
#'   '    <soap:address location="https://example.com/soap"/>',
#'   '  </port></service>',
#'   '</definitions>'
#' ), tmp)
#' svc <- soap_client(tmp)
#' svc$list_namespaces()
#' svc$describe_operation("GetOrder")
#' svc$describe_type("Order")
#' unlink(tmp)
#'
#' @export
Service <- R6::R6Class(
  "Service",
  public = list(
    #' @field wsdl The WSDLParser instance.
    wsdl = NULL,
    #' @field client The Client instance.
    client = NULL,
    #' @field factory The Factory instance.
    factory = NULL,
    #' @field service_name The name of the selected service.
    service_name = NULL,
    #' @field port_name The name of the selected port.
    port_name = NULL,

    #' @description
    #' Initialize the Service.
    #' @param wsdl_path Path or URL to the WSDL file.
    #' @param service_name Name of the service to use (optional).
    #' @param port_name Name of the port to use (optional).
    #' @param verbose Logical, whether to print debug info.
    #' @param config Optional \code{httr2} request modifier function or configuration list.
    #' @param transport Optional transport function taking an \code{httr2_request}
    #'   (default: \code{httr2::req_perform}).
    #' @param wsdl_config Optional \code{httr2} request modifier function or configuration list
    #'   used when fetching remote WSDLs and external XSD schemas (defaults to \code{config}).
    #' @param wsdl_fetcher Optional transport function taking an \code{httr2_request} used
    #'   when fetching remote WSDLs and external XSD schemas (defaults to \code{transport}).
    #' @param cache_dir Optional directory path for caching remote WSDL and XSD documents on disk,
    #'   \code{TRUE} to use \code{tools::R_user_dir("soapr", which = "cache")}, or \code{NULL} /
    #'   \code{FALSE} to disable caching (default: \code{NULL}).
    #' @param cache_ttl Maximum cache entry age in seconds before re-fetching remote WSDL/XSD
    #'   documents (default: \code{Inf}).
    #' @param force_refresh Logical; if \code{TRUE}, bypass existing disk cache entries and
    #'   re-fetch remote WSDL/XSD documents (default: \code{FALSE}).
    #' @param schema_loader Optional function taking a URI/path and returning an
    #'   \code{xml_document} or XML string for external schema resolution.
    #' @param persist_cookies Logical; if \code{TRUE}, preserve HTTP session cookies across
    #'   requests on the underlying \code{\link{Client}} (default: \code{TRUE}).
    #' @param cookie_file Optional path to a Netscape cookie jar file (default: \code{NULL}).
    initialize = function(wsdl_path,
                          service_name = NULL,
                          port_name = NULL,
                          verbose = FALSE,
                          config = NULL,
                          transport = httr2::req_perform,
                          wsdl_config = config,
                          wsdl_fetcher = NULL,
                          cache_dir = NULL,
                          cache_ttl = Inf,
                          force_refresh = FALSE,
                          schema_loader = NULL,
                          persist_cookies = TRUE,
                          cookie_file = NULL) {
      effective_wsdl_fetcher <- if (!is.null(wsdl_fetcher)) wsdl_fetcher else transport
      self$wsdl <- WSDLParser$new(
        wsdl_path,
        schema_loader = schema_loader,
        config = wsdl_config,
        fetcher = effective_wsdl_fetcher,
        cache_dir = cache_dir,
        cache_ttl = cache_ttl,
        force_refresh = force_refresh,
        verbose = verbose
      )

      services <- self$wsdl$get_services()
      if (length(services) == 0) {
        soap_abort_wsdl("No services found in WSDL.")
      }

      # Select Service
      if (is.null(service_name)) {
        service_def <- services[[1]]
      } else {
        service_def <- purrr::detect(services, ~ identical(.x$name, service_name))
        if (is.null(service_def)) {
          avail_svcs <- paste(purrr::map_chr(services, "name"), collapse = ", ")
          soap_abort_wsdl(c(
            "Service {.val {service_name}} not found in WSDL.",
            "i" = "Available services: {avail_svcs}"
          ))
        }
      }
      self$service_name <- service_def$name

      if (length(service_def$ports) == 0) {
        svc_nm <- self$service_name
        soap_abort_wsdl("No ports found in service {.val {svc_nm}}.")
      }

      # Select Port
      if (is.null(port_name)) {
        soap_port <- purrr::detect(
          service_def$ports,
          ~ identical(.x$soap_version, "1.1") || identical(.x$soap_version, "1.2")
        )
        port_def <- if (!is.null(soap_port)) soap_port else service_def$ports[[1]]
      } else {
        port_def <- purrr::detect(service_def$ports, ~ identical(.x$name, port_name))
        if (is.null(port_def)) {
          svc_nm <- self$service_name
          avail_ports <- paste(purrr::map_chr(service_def$ports, "name"), collapse = ", ")
          soap_abort_wsdl(c(
            "Port {.val {port_name}} not found in service {.val {svc_nm}}.",
            "i" = "Available ports: {avail_ports}"
          ))
        }
      }
      self$port_name <- port_def$name

      self$factory <- Factory$new(self$wsdl)
      self$client <- Client$new(
        self$wsdl,
        port_def,
        self$factory,
        transport = transport,
        verbose = verbose,
        config = config,
        persist_cookies = persist_cookies,
        cookie_file = cookie_file
      )
    },

    #' @description
    #' List all available services.
    #' @return A character vector of service names.
    list_services = function() {
      unname(purrr::map_chr(self$wsdl$get_services(), "name"))
    },

    #' @description
    #' List all available ports for the current service.
    #' @return A character vector of port names.
    list_ports = function() {
      svc <- purrr::detect(
        self$wsdl$get_services(),
        ~ identical(.x$name, self$service_name)
      )
      if (is.null(svc)) {
        return(character(0))
      }
      unname(purrr::map_chr(svc$ports, "name"))
    },

    #' @description
    #' List discovered schema target namespaces mapped by preferred prefix.
    #' @return A named character vector of namespace URIs keyed by prefix
    #'   (or \code{""} when unbound).
    list_namespaces = function() {
      self$factory$list_namespaces()
    },

    #' @description
    #' Print a concise summary of the Service.
    #' @param ... Additional arguments (unused).
    #' @return Invisibly returns \code{self}.
    print = function(...) {
      services <- tryCatch(self$wsdl$get_services(), error = function(e) list())
      svc_names <- if (length(services) > 0L) {
        unname(vapply(services, function(s) s$name %||% "", character(1)))
      } else {
        character(0)
      }
      ports <- tryCatch(self$list_ports(), error = function(e) character(0))
      soap_ver <- if (!is.null(self$client) && !is.null(self$client$port_def)) {
        self$client$port_def$soap_version %||% "1.1"
      } else {
        "1.1"
      }
      endpoint <- if (!is.null(self$client) && !is.null(self$client$port_def)) {
        self$client$port_def$location %||% "(none)"
      } else {
        "(none)"
      }
      n_ops <- if (!is.null(self$client) && !is.null(self$client$operations)) {
        length(self$client$operations)
      } else {
        0L
      }

      cli::cat_line(cli::cli_fmt({
        cli::cli_text(cli::style_bold("<soapr::Service>"))
        svc_line <- paste0(cli::style_dim("Service:    "), self$service_name %||% "(none)")
        if (length(svc_names) > 1L) {
          svc_line <- paste0(
            svc_line,
            cli::style_dim(sprintf(" (available: %s)", paste(svc_names, collapse = ", ")))
          )
        }
        port_line <- paste0(
          cli::style_dim("Port:       "),
          sprintf("%s (SOAP %s)", self$port_name %||% "(none)", soap_ver)
        )
        if (length(ports) > 1L) {
          port_line <- paste0(
            port_line,
            cli::style_dim(sprintf(" (available: %s)", paste(ports, collapse = ", ")))
          )
        }
        ep_line <- paste0(cli::style_dim("Endpoint:   "), endpoint)
        ops_line <- paste0(cli::style_dim("Operations: "), as.integer(n_ops))
        info_lines <- c(svc_line, port_line, ep_line, ops_line)
        n_unsup <- if (!is.null(self$wsdl$unsupported)) length(self$wsdl$unsupported) else 0L
        if (n_unsup > 0L) {
          unsup_line <- paste0(
            cli::style_dim("Unsupported: "),
            sprintf("%d construct(s) detected (see $wsdl$unsupported)", n_unsup)
          )
          info_lines <- c(info_lines, unsup_line)
        }
        cli::cli_bullets(soap_escape_cli_braces(soap_named_chr(
          info_lines,
          " "
        )))
      }))
      invisible(self)
    },

    #' @description
    #' Describe a SOAP operation on the active port.
    #' @param name Operation name to inspect.
    #' @return Invisibly returns the structured operation description list.
    describe_operation = function(name) {
      self$client$describe_operation(name)
    },

    #' @description
    #' Describe a WSDL schema type.
    #' @param name Type name to inspect (local name, \code{"{ns}local"}, or \code{"prefix:local"}).
    #' @param ns Optional namespace URI to disambiguate colliding type names.
    #' @return Invisibly returns the type definition list.
    describe_type = function(name, ns = NULL) {
      self$factory$describe_type(name, ns = ns)
    }
  )
)

#' Create a Dynamic SOAP Client
#'
#' Convenience wrapper around \code{\link{Service}$new()} that parses a WSDL
#' file or URL and initializes the dynamic SOAP client and type factory.
#'
#' @param wsdl Path or URL to the WSDL file.
#' @param service Name of the service to select (optional; defaults to first
#'   available service).
#' @param port Name of the port to select (optional; defaults to first
#'   available port).
#' @param ... Additional arguments forwarded to \code{\link{Service}$new()}
#'   (such as \code{verbose}, \code{config}, \code{transport},
#'   \code{wsdl_config}, \code{wsdl_fetcher}, \code{cache_dir},
#'   \code{cache_ttl}, \code{force_refresh}, \code{schema_loader},
#'   \code{persist_cookies}, or \code{cookie_file}).
#' @return A \code{\link{Service}} instance exposing \code{$client},
#'   \code{$factory}, \code{$list_services()}, \code{$list_ports()},
#'   \code{$list_namespaces()}, \code{$describe_operation()}, and
#'   \code{$describe_type()}.
#' @export
soap_client <- function(wsdl, service = NULL, port = NULL, ...) {
  Service$new(
    wsdl_path = wsdl,
    service_name = service,
    port_name = port,
    ...
  )
}
