#' Generator Class
#'
#' Generates a standalone, Roxygen-documented R client package from a WSDL
#' definition.
#'
#' @details
#' Generated \code{TypeFactory} constructors preserve clean bare method names for
#' unambiguous schema types (\code{client$types$Order(...)}) and assign
#' deterministic prefix-qualified names (such as \code{bill_Header} vs
#' \code{ship_Header}) when multiple namespaces define the same local name. Every
#' generated \code{soap_object} retains its XML local name in \code{soap_type}
#' and namespace URI in \code{soap_ns}, and generated operations match responses
#' against the WSDL operation's declared \code{output_element}.
#'
#' @examples
#' tmp <- tempfile(fileext = ".wsdl")
#' out_dir <- tempfile("soapr_gen_ex_")
#' dir.create(out_dir)
#' writeLines(c(
#'   '<definitions xmlns="http://schemas.xmlsoap.org/wsdl/"',
#'   '             xmlns:soap="http://schemas.xmlsoap.org/wsdl/soap/"',
#'   '             xmlns:xsd="http://www.w3.org/2001/XMLSchema"',
#'   '             xmlns:tns="urn:orders" targetNamespace="urn:orders">',
#'   '  <types><xsd:schema targetNamespace="urn:orders">',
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
#' wsdl <- WSDLParser$new(tmp)
#' gen <- Generator$new(wsdl)
#' gen$generate_package(out_dir, "ordersclient")
#' list.files(file.path(out_dir, "ordersclient", "R"))
#' unlink(c(tmp, out_dir), recursive = TRUE)
#'
#' @export
Generator <- R6::R6Class(
  "Generator",
  public = list(
    #' @field wsdl The WSDLParser instance.
    wsdl = NULL,

    #' @description
    #' Initialize the Generator.
    #' @param wsdl A WSDLParser instance.
    initialize = function(wsdl) {
      self$wsdl <- wsdl
    },

    #' @description
    #' Generate the R package.
    #' @param path The output directory path.
    #' @param package_name The name of the package to generate.
    #' @param author The package author name for DESCRIPTION.
    #' @param email The package maintainer email for DESCRIPTION.
    #' @param license_holder The copyright holder name for LICENSE.
    #' @param quiet Logical; if \code{TRUE}, suppress progress messages during package generation.
    generate_package = function(
      path,
      package_name,
      author = "Package Author",
      email = "author@example.com",
      license_holder = paste(package_name, "authors"),
      quiet = FALSE
    ) {
      if (!is.logical(quiet) || length(quiet) != 1L || is.na(quiet)) {
        soap_abort("{.arg quiet} must be {.code TRUE} or {.code FALSE}.")
      }
      # Create directories
      pkg_path <- file.path(path, package_name)
      if (!dir.exists(pkg_path)) {
        dir.create(pkg_path, recursive = TRUE)
      }
      if (!dir.exists(file.path(pkg_path, "R"))) {
        dir.create(file.path(pkg_path, "R"), recursive = TRUE)
      }

      if (!quiet) {
        services <- self$wsdl$get_services()
        n_svcs <- length(services)
        n_ports <- sum(vapply(services, function(s) length(s$ports), integer(1)))
        n_ops <- length(private$collect_all_operations())
        n_types <- length(self$wsdl$get_type_definitions())
        cli::cli_alert_info(
          paste0(
            "Generating {.pkg {package_name}} ({n_svcs} service(s), {n_ports} port(s), ",
            "{n_ops} operation(s), {n_types} schema definition(s))..."
          )
        )
      }

      # Create DESCRIPTION
      self$write_description(pkg_path, package_name, author = author, email = email)

      # Create README.md
      self$write_readme(pkg_path, package_name)

      # Create License
      private$write_license(pkg_path, package_name, license_holder = license_holder)

      # Create R/utils.R (helper functions)
      self$write_utils(pkg_path)

      # Create R/types.R (constructors)
      self$write_types(pkg_path)

      # Create R/sysdata.rda (internal schema and service metadata)
      self$write_sysdata(pkg_path)

      # Create R/schema.R (type definitions for deserialization)
      self$write_schema(pkg_path)

      # Create R/client.R (operations)
      self$write_client(pkg_path)

      # Create R/detached_docs.R (operations)
      self$write_detached_documentation(pkg_path)

      # Document package
      self$write_documentation(pkg_path, quiet = quiet)

      # Inform user
      if (!quiet) {
        cli::cli_alert_success("Generated {.pkg {package_name}} at {.path {pkg_path}}")
      }
    },

    #' @description
    #' Generate package documentation.
    #' @param path The package directory path.
    #' @param quiet Logical; if \code{TRUE}, suppress roxygen2 output messages.
    write_documentation = function(path, quiet = FALSE) {
      desc_path <- file.path(path, "DESCRIPTION")
      pkg_name <- if (file.exists(desc_path)) {
        tryCatch(
          {
            dcf <- read.dcf(desc_path, fields = "Package")
            if (nrow(dcf) > 0L) {
              val <- unname(dcf[1L, "Package"])
              if (!is.na(val) && nzchar(trimws(val))) trimws(val) else NULL
            } else {
              NULL
            }
          },
          error = function(e) NULL
        )
      } else {
        NULL
      }
      was_loaded <- !is.null(pkg_name) && isNamespaceLoaded(pkg_name)

      on.exit(
        {
          if (!was_loaded && !is.null(pkg_name) && nzchar(pkg_name)) {
            search_name <- paste0("package:", pkg_name)
            if (search_name %in% search()) {
              tryCatch(
                detach(search_name, character.only = TRUE, unload = TRUE),
                error = function(e) NULL
              )
            }
            if (isNamespaceLoaded(pkg_name)) {
              tryCatch(unloadNamespace(pkg_name), error = function(e) NULL)
            }
          }
        },
        add = TRUE
      )

      if (isTRUE(quiet)) {
        suppressMessages(
          roxygen2::roxygenize(path, roclets = c("rd", "namespace", "collate"))
        )
      } else {
        roxygen2::roxygenize(path, roclets = c("rd", "namespace", "collate"))
      }
    },

    #' @description
    #' Write the DESCRIPTION file.
    #' @param path The package directory path.
    #' @param name The package name.
    #' @param author The package author name.
    #' @param email The package maintainer email.
    write_description = function(path, name, author = "Package Author", email = "author@example.com") {
      safe_author <- private$normalize_metadata_value(author, "Package Author", escape_quotes = TRUE)
      safe_email <- private$normalize_metadata_value(email, "author@example.com", escape_quotes = TRUE)
      view <- list(
        package_name = name,
        author = safe_author,
        email = safe_email
      )
      template <- private$read_template("DESCRIPTION.mustache")
      content <- whisker::whisker.render(template, view)
      writeLines(content, file.path(path, "DESCRIPTION"))
    },

    #' @description
    #' Write the README.md file. If an existing \code{README.md} contains
    #' \code{<!-- soapr:start -->} and \code{<!-- soapr:end -->} markers, only
    #' the content between those markers is updated; if an existing
    #' \code{README.md} lacks both markers, it is left untouched.
    #' @param path The package directory path.
    #' @param name The package name.
    write_readme = function(path, name) {
      readme_path <- file.path(path, "README.md")
      view <- private$get_readme_view_model(name)
      template <- private$read_template("README.mustache")
      rendered <- whisker::whisker.render(template, view)
      rendered_lines <- strsplit(rendered, "\n", fixed = TRUE)[[1L]]

      if (!file.exists(readme_path)) {
        writeLines(rendered_lines, readme_path)
        return(invisible(readme_path))
      }

      existing_lines <- readLines(readme_path, warn = FALSE)
      start_idx <- which(trimws(existing_lines) == "<!-- soapr:start -->")
      end_idx <- which(trimws(existing_lines) == "<!-- soapr:end -->")

      if (length(start_idx) != 1L || length(end_idx) != 1L || start_idx >= end_idx) {
        cli::cli_alert_info(
          paste0(
            "Skipped updating {.file README.md} (missing {.code <!-- soapr:start -->} / ",
            "{.code <!-- soapr:end -->} markers). Add both markers to opt in to automatic regeneration."
          )
        )
        return(invisible(readme_path))
      }

      gen_start <- which(trimws(rendered_lines) == "<!-- soapr:start -->")[[1L]]
      gen_end <- which(trimws(rendered_lines) == "<!-- soapr:end -->")[[1L]]
      gen_block <- rendered_lines[seq.int(gen_start, gen_end)]

      before <- if (start_idx > 1L) existing_lines[seq_len(start_idx - 1L)] else character(0)
      after <- if (end_idx < length(existing_lines)) {
        existing_lines[seq.int(end_idx + 1L, length(existing_lines))]
      } else {
        character(0)
      }
      writeLines(c(before, gen_block, after), readme_path)
      invisible(readme_path)
    },

    #' @description
    #' Write the utils.R file.
    #' @param path The package directory path.
    write_utils = function(path) {
      view <- list(
        element_form_default = self$wsdl$element_form_default,
        attribute_form_default = self$wsdl$attribute_form_default,
        target_namespace = self$wsdl$get_target_namespace()
      )
      runtime_modules <- c(
        "runtime-xml.R",
        "runtime-http.R",
        "runtime-faults.R",
        "runtime-types.R",
        "runtime-deserialize.R",
        "runtime-print.R"
      )
      runtime <- unlist(
        lapply(runtime_modules, function(mod) c(private$read_template("runtime", mod), "")),
        use.names = FALSE
      )
      template <- private$read_template("utils.R")
      wrappers <- whisker::whisker.render(template, view)
      writeLines(c(runtime, wrappers), file.path(path, "R", "utils.R"))
    },

    #' @description
    #' Write the types.R file.
    #' @param path The package directory path.
    write_types = function(path) {
      view <- private$get_types_view_model()
      template <- private$read_template("types.mustache")
      content <- whisker::whisker.render(template, view)
      writeLines(content, file.path(path, "R", "types.R"))
    },

    #' @description
    #' Write internal package data (\code{R/sysdata.rda}) containing parsed
    #' schema and service metadata.
    #' @param path The package directory path.
    write_sysdata = function(path) {
      r_dir <- file.path(path, "R")
      if (!dir.exists(r_dir)) {
        dir.create(r_dir, recursive = TRUE)
      }
      sysdata_env <- new.env(parent = emptyenv())
      sysdata_env$.soapr_schema <- self$wsdl$get_type_definitions()
      sysdata_env$.soapr_services_meta <- self$wsdl$get_services()
      save(
        list = c(".soapr_schema", ".soapr_services_meta"),
        envir = sysdata_env,
        file = file.path(r_dir, "sysdata.rda"),
        compress = "gzip",
        version = 2L
      )
      invisible(file.path(r_dir, "sysdata.rda"))
    },

    #' @description
    #' Write the schema.R file.
    #' @param path The package directory path.
    write_schema = function(path) {
      if (!file.exists(file.path(path, "R", "sysdata.rda"))) {
        self$write_sysdata(path)
      }
      template <- private$read_template("schema.mustache")
      content <- whisker::whisker.render(template, list())
      writeLines(content, file.path(path, "R", "schema.R"))
    },

    #' @description
    #' Write the client.R file.
    #' @param path The package directory path.
    write_client = function(path) {
      if (!file.exists(file.path(path, "R", "sysdata.rda"))) {
        self$write_sysdata(path)
      }
      view <- private$get_client_view_model()
      template <- private$read_template("client.mustache")
      content <- whisker::whisker.render(template, view)
      writeLines(content, file.path(path, "R", "client.R"))
    },

    #' @description
    #' Write the detached_docs.R file.
    #' @param path The package directory path.
    write_detached_documentation = function(path) {
      view <- private$get_detached_docs_view_model()
      template <- private$read_template("detached_docs.mustache")
      content <- whisker::whisker.render(template, view)
      writeLines(content, file.path(path, "R", "detached_docs.R"))
    }
  ),
  private = list(
    normalize_metadata_value = function(val, default, escape_quotes = FALSE) {
      normalized <- if (
        is.null(val) ||
          length(val) != 1L ||
          is.na(val) ||
          !nzchar(trimws(as.character(val)))
      ) {
        default
      } else {
        as.character(val)
      }
      if (escape_quotes) {
        normalized <- gsub("\\\\", "\\\\\\\\", normalized)
        normalized <- gsub('"', '\\\\"', normalized)
      }
      normalized
    },
    quote_r_ident = function(name) {
      gen_quote_r_ident(name)
    },
    escape_r_string = function(x) {
      gen_escape_r_string(x)
    },
    resolve_input_element = function(op_def, fallback_name) {
      gen_resolve_input_element(op_def, fallback_name)
    },
    write_license = function(path, package_name, license_holder = paste(package_name, "authors")) {
      year <- format(Sys.Date(), "%Y")
      holder <- private$normalize_metadata_value(license_holder, paste(package_name, "authors"))
      writeLines(
        c(
          paste("YEAR:", year),
          paste("COPYRIGHT HOLDER:", holder)
        ),
        file.path(path, "LICENSE")
      )
    },
    read_template = function(...) {
      path <- do.call(system.file, c(list("templates", ...), list(package = "soapr")))
      readLines(path, warn = FALSE)
    },
    get_readme_view_model = function(package_name) {
      services <- self$wsdl$get_services()
      endpoints <- character(0)
      for (svc in services) {
        for (port in svc$ports) {
          loc <- port$location
          if (soap_is_nonempty_scalar(loc)) {
            endpoints <- c(endpoints, trimws(as.character(loc)))
          }
        }
      }
      endpoints <- unique(endpoints[nzchar(endpoints)])

      src <- self$wsdl$source
      wsdl_url <- if (soap_is_nonempty_scalar(src) && grepl("^https?://", trimws(src), ignore.case = TRUE)) {
        trimws(src)
      } else {
        NULL
      }

      tns <- self$wsdl$get_target_namespace()
      tns_trim <- if (soap_is_nonempty_scalar(tns)) trimws(as.character(tns)) else ""
      target_ns <- if (nzchar(tns_trim)) tns_trim else NULL

      ops <- sort(names(private$collect_all_operations()))

      list(
        package_name = package_name,
        package_title = paste("SOAP Client for", package_name),
        endpoints = endpoints,
        wsdl_url = wsdl_url,
        target_namespace = target_ns,
        has_service_info = length(endpoints) > 0L || !is.null(wsdl_url) || !is.null(target_ns),
        operations = ops,
        has_operations = length(ops) > 0L
      )
    },
    get_types_view_model = function() {
      gen_build_types_view_model(self$wsdl$get_type_definitions())
    },
    collect_all_operations = function() {
      gen_collect_all_operations(self$wsdl)
    },
    get_detached_docs_view_model = function() {
      gen_detached_docs_vm(self$wsdl)
    },
    get_client_view_model = function() {
      gen_build_client_view_model(self$wsdl)
    },
    process_operation_args = function(op_name, op_def, types) {
      gen_process_operation_args(op_name, op_def, types)
    }
  )
)

#' Generate a Static SOAP Client Package
#'
#' Convenience wrapper that parses a WSDL file or URL (or accepts an existing
#' \code{\link{WSDLParser}} instance) and generates a standalone R package via
#' \code{\link{Generator}}.
#'
#' @param wsdl Path or URL to a WSDL file, or a \code{\link{WSDLParser}} object.
#' @param path Output directory path where the package directory will be created.
#' @param package_name Name of the R package to generate.
#' @param ... Additional arguments passed to \code{WSDLParser$new()}
#'   (\code{schema_loader}, \code{config}, \code{fetcher}, \code{cache_dir},
#'   \code{cache_ttl}, \code{force_refresh}, \code{verbose}) and/or
#'   \code{Generator$generate_package()} (\code{author}, \code{email},
#'   \code{license_holder}, \code{quiet}).
#' @return Invisibly returns the generated package directory path.
#' @export
soap_generate <- function(wsdl, path, package_name, ...) {
  dots <- list(...)
  parser_arg_names <- c(
    "schema_loader", "config", "fetcher", "cache_dir", "cache_ttl", "force_refresh", "verbose"
  )
  gen_arg_names <- c("author", "email", "license_holder", "quiet")

  if (length(dots) > 0L) {
    dot_names <- names(dots)
    if (is.null(dot_names) || any(!nzchar(dot_names))) {
      soap_abort("All optional arguments in {.code ...} passed to {.fn soap_generate} must be named.")
    }
    unknown <- setdiff(dot_names, c(parser_arg_names, gen_arg_names))
    if (length(unknown) > 0L) {
      soap_abort(
        "Unknown argument(s) passed to {.fn soap_generate}: {.val {unknown}}."
      )
    }
  }

  parser_args <- dots[intersect(names(dots), parser_arg_names)]
  if (inherits(wsdl, "WSDLParser")) {
    if (length(parser_args) > 0L) {
      soap_abort(
        paste0(
          "Cannot pass {.cls WSDLParser} option(s) ({.arg {names(parser_args)}}) ",
          "when {.arg wsdl} is already a {.cls WSDLParser} instance."
        )
      )
    }
    parser <- wsdl
  } else {
    parser <- WSDLParser$new(
      path_or_url = wsdl,
      schema_loader = dots[["schema_loader"]],
      config = dots[["config"]],
      fetcher = dots[["fetcher"]],
      cache_dir = dots[["cache_dir"]],
      cache_ttl = if ("cache_ttl" %in% names(dots)) dots[["cache_ttl"]] else Inf,
      force_refresh = if ("force_refresh" %in% names(dots)) dots[["force_refresh"]] else FALSE,
      verbose = if ("verbose" %in% names(dots)) dots[["verbose"]] else FALSE
    )
  }

  gen <- Generator$new(parser)
  gen_args <- dots[intersect(names(dots), gen_arg_names)]
  do.call(
    gen$generate_package,
    c(list(path = path, package_name = package_name), gen_args)
  )
  invisible(file.path(path, package_name))
}
