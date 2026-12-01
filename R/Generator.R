#' Generator Class
#'
#' Generates a static R package from a WSDL.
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
    generate_package = function(
      path,
      package_name,
      author = "Package Author",
      email = "author@example.com",
      license_holder = paste(package_name, "authors")
    ) {
      # Create directories
      pkg_path <- file.path(path, package_name)
      if (!dir.exists(pkg_path)) {
        dir.create(pkg_path, recursive = TRUE)
      }
      if (!dir.exists(file.path(pkg_path, "R"))) {
        dir.create(file.path(pkg_path, "R"), recursive = TRUE)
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

      # Create R/schema.R (type definitions for deserialization)
      self$write_schema(pkg_path)

      # Create R/client.R (operations)
      self$write_client(pkg_path)

      # Create R/detached_docs.R (operations)
      self$write_detached_documentation(pkg_path)

      # Document package
      self$write_documentation(pkg_path)

      # Inform user
      message(paste("Package generated at:", pkg_path))
    },

    #' @description
    #' Generate package documentation.
    #' @param path The package directory path.
    write_documentation = function(path) {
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

      roxygen2::roxygenize(path, roclets = c("rd", "namespace", "collate"))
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
    #' Write the README.md file.
    #' @param path The package directory path.
    #' @param name The package name.
    write_readme = function(path, name) {
      view <- private$get_readme_view_model(name)
      template <- private$read_template("README.mustache")
      readme <- whisker::whisker.render(template, view)
      writeLines(readme, file.path(path, "README.md"))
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
      runtime <- private$read_template("runtime.R")
      template <- private$read_template("utils.R")
      wrappers <- whisker::whisker.render(template, view)
      writeLines(c(runtime, "", wrappers), file.path(path, "R", "utils.R"))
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
    #' Write the schema.R file.
    #' @param path The package directory path.
    write_schema = function(path) {
      view <- list(
        types_code = paste(
          trimws(capture.output(dput(self$wsdl$get_type_definitions()))),
          collapse = "\n"
        )
      )
      template <- private$read_template("schema.mustache")
      content <- whisker::whisker.render(template, view)
      writeLines(content, file.path(path, "R", "schema.R"))
    },

    #' @description
    #' Write the client.R file.
    #' @param path The package directory path.
    write_client = function(path) {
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
      reserved <- c(
        "if", "else", "repeat", "while", "function", "for", "in", "next", "break",
        "TRUE", "FALSE", "NULL", "Inf", "NaN", "NA",
        "NA_integer_", "NA_real_", "NA_complex_", "NA_character_", "..."
      )
      is_reserved <- name %in% reserved || grepl("^\\.\\.[0-9]+$", name)
      if (!is_reserved && identical(make.names(name), name)) {
        return(name)
      }
      escaped <- gsub("\\\\", "\\\\\\\\", name)
      escaped <- gsub("`", "\\\\`", escaped, fixed = TRUE)
      paste0("`", escaped, "`")
    },
    escape_r_string = function(x) {
      x <- gsub("\\\\", "\\\\\\\\", x)
      x <- gsub('"', '\\\\"', x, fixed = TRUE)
      gsub("'", "\\\\'", x, fixed = TRUE)
    },
    resolve_input_element = function(op_def, fallback_name) {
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
    read_template = function(name) {
      readLines(system.file("templates", name, package = "soapr"), warn = FALSE)
    },
    get_readme_view_model = function(package_name) {
      # Basic view model for README
      list(
        package_name = package_name,
        package_title = paste("SOAP Client for", package_name)
      )
    },
    get_types_view_model = function() {
      types <- self$wsdl$get_type_definitions()

      # Helper to check if type is simple/enum
      is_simple <- function(t) t$kind == "simple"

      # Helper function to generate argument string and body
      # ... (logic from before) ...

      process_attribute <- function(attr) {
        # Strict types handle required checks; parameters default to NA when omitted.
        default_val <- "NA"
        doc_text <- attr$documentation %||% paste("Attribute", attr$name)
        param_doc <- paste(attr$name, doc_text)
        r_name <- private$quote_r_ident(attr$name)

        list(
          arg = paste(r_name, "=", default_val),
          body = as.name(attr$name),
          param_doc = param_doc,
          name = attr$name
        )
      }

      process_element <- function(el) {
        is_unbounded <- !is.na(el$maxOccurs) && el$maxOccurs == "unbounded"
        el_type <- el$type
        el_name <- el$name
        el_doc <- el$documentation

        default_val <- if (is_unbounded) "list()" else "NA"
        doc_text <- el_doc %||% paste(el_type)
        param_doc <- paste(el_name, doc_text)
        r_name <- private$quote_r_ident(el_name)

        list(
          arg = paste(r_name, "=", default_val),
          body = as.name(el_name),
          param_doc = param_doc,
          name = el_name
        )
      }

      type_list <- purrr::imap(
        types,
        function(.x, .y) {
          if (.x$kind == "complex") {
            attributes_handling <- purrr::map(.x$attributes, process_attribute)
            elements_handling <- purrr::map(.x$elements, process_element)
            val_field <- if (!is.null(.x$value_field)) .x$value_field else "value"
            if (isTRUE(.x$simple_content)) {
              r_val_field <- private$quote_r_ident(val_field)
              elements_handling[[val_field]] <- list(
                arg = paste(r_val_field, "= NA"),
                body = as.name(val_field),
                param_doc = sprintf("%s Text content (%s).", val_field, .x$base %||% "string"),
                name = val_field,
                type_override = .x$base
              )
            }

            # build return elements
            args <- paste(
              c(
                purrr::map_chr(attributes_handling, ~ .x$arg),
                purrr::map_chr(elements_handling, ~ .x$arg)
              ),
              collapse = ", "
            )

            body <- c(
              purrr::map(attributes_handling, ~ .x$body),
              purrr::map(elements_handling, ~ .x$body)
            )
            body <- if (length(body) > 0) {
              paste(trimws(capture.output(dput(body))), collapse = " ")
            } else {
              "list()"
            }

            param_docs <- c(
              purrr::map_chr(attributes_handling, ~ .x$param_doc),
              purrr::map_chr(elements_handling, ~ .x$param_doc)
            )
            param_docs <- purrr::set_names(param_docs, NULL)
            param_docs_str <- if (length(param_docs) > 0) {
              paste(sprintf("#' @param %s", param_docs), collapse = "\n    ")
            } else {
              ""
            }

            # Fix attribute names: we want the names of the attributes, not the list of definitions
            attr_names <- if (length(.x$attributes) > 0) {
              paste(
                trimws(capture.output(dput(names(.x$attributes)))),
                collapse = " "
              )
            }

            doc_str <- .x$documentation %||% paste("Constructor for", .y)

            # Generate validation code (match.arg)
            validations <- c()

            # Helper to check for enum and update arg/validation
            process_enum <- function(item, item_def) {
              type_name <- item$type_override %||% if (!is.null(item_def)) item_def$type else NULL
              if (!is.null(type_name)) {
                type_def <- types[[type_name]]
                if (
                  !is.null(type_def) &&
                    type_def$kind == "simple" &&
                    !is.null(type_def$values)
                ) {
                  # It is an Enum
                  vals_str <- paste(
                    sprintf('"%s"', type_def$values),
                    collapse = ", "
                  )
                  choices_vec <- sprintf("c(%s)", vals_str)

                  # Check if optional
                  is_optional <- TRUE
                  if (
                    !is.null(item_def) &&
                      !is.null(item_def$use) &&
                      !is.na(item_def$use) &&
                      item_def$use == "required"
                  ) {
                    is_optional <- FALSE
                  }
                  if (
                    !is.null(item_def) &&
                      !is.null(item_def$minOccurs) &&
                      !is.na(item_def$minOccurs) &&
                      as.integer(item_def$minOccurs) > 0
                  ) {
                    is_optional <- FALSE
                  }

                  is_nillable <- !is.null(item_def) && isTRUE(item_def$nillable)
                  r_item_name <- private$quote_r_ident(item$name)

                  if (is_optional) {
                    # Optional: default to NA, validate only if not NULL/nil/NA
                    item$arg <- sprintf("%s = NA", r_item_name)
                    validations <<- c(
                      validations,
                      sprintf(
                        paste0(
                          "if (!is.null(%s) && !soap_is_nil(%s) && ",
                          "!(is.atomic(%s) && length(%s) == 1L && is.na(%s))) %s <- match.arg(%s, %s)"
                        ),
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        choices_vec
                      )
                    )
                  } else if (is_nillable) {
                    # Required nillable: no default, allow NULL/soap_nil()/NA to serialize as xsi:nil="true"
                    item$arg <- r_item_name
                    validations <<- c(
                      validations,
                      sprintf(
                        paste0(
                          "if (!is.null(%s) && !soap_is_nil(%s) && ",
                          "!(is.atomic(%s) && length(%s) == 1L && is.na(%s))) %s <- match.arg(%s, %s)"
                        ),
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        r_item_name,
                        choices_vec
                      )
                    )
                  } else {
                    # Required non-nillable: STRICT - No default, explicit choices in match.arg
                    item$arg <- r_item_name
                    validations <<- c(
                      validations,
                      sprintf(
                        "%s <- match.arg(%s, %s)",
                        r_item_name,
                        r_item_name,
                        choices_vec
                      )
                    )
                  }
                }
              }
              return(item)
            }

            # Process attributes for Enums
            attributes_handling <- purrr::map(
              attributes_handling,
              function(attr) {
                attr_def <- .x$attributes[[attr$name]]
                process_enum(attr, attr_def)
              }
            )

            # Process elements for Enums
            elements_handling <- purrr::map(elements_handling, function(elem) {
              elem_def <- .x$elements[[elem$name]]
              process_enum(elem, elem_def)
            })

            # Re-build args string with updated signatures
            args <- paste(
              c(
                purrr::map_chr(attributes_handling, ~ .x$arg),
                purrr::map_chr(elements_handling, ~ .x$arg)
              ),
              collapse = ", "
            )

            validation_code <- if (length(validations) > 0) {
              paste(validations, collapse = "\n      ")
            } else {
              NULL
            }

            list(
              name = private$escape_r_string(.y),
              r_name = private$quote_r_ident(.y),
              doc = doc_str,
              param_docs_str = param_docs_str,
              args = args,
              attr_names = attr_names,
              has_attrs = !is.null(attr_names),
              is_simple_content = isTRUE(.x$simple_content),
              value_field = private$escape_r_string(val_field),
              body = body,
              validation_code = validation_code,
              is_complex = TRUE
            )
          } else if (.x$kind == "element") {
            # Simple Element Type
            # Generate a constructor-like function
            # Argument: The element name

            arg_name <- .x$name
            r_arg_name <- private$quote_r_ident(arg_name)
            doc_str <- .x$documentation %||% paste("Create", .y)

            # Since it's a simple type (element wrapper), we just pass it through
            # But we can add validation if we want, or just documentation.
            # For consistency with complex types, we might wrap it or just return it?
            # Existing Factory logic for simple types might expect just the value.

            # Let's generate a method that takes the value as a single argument defaulting to NA.

            list(
              name = private$escape_r_string(.y),
              r_name = private$quote_r_ident(.y),
              doc = doc_str,
              param_docs_str = sprintf("#' @param %s The value.", arg_name),
              args = paste0(r_arg_name, " = NA"),
              attr_names = NULL, # No complex attributes
              has_attrs = FALSE,
              body = r_arg_name,
              validation_code = NULL,
              is_complex = FALSE
            )
          } else if (.x$kind == "simple") {
            # Enum / SimpleType with restriction
            if (!is.null(.x$values) && length(.x$values) > 0) {
              arg_name <- .y # Use type name as arg name? or 'value'
              # But we usually name arg same as Type if no other context.
              # Let's use 'value'.
              arg_name <- "value"

              vals_str <- paste(
                sprintf('"%s"', .x$values),
                collapse = ", "
              )
              choices_vec <- sprintf("c(%s)", vals_str)

              # Guard NULL/soap_nil/NA default while validating explicit enum values
              validation_code <- sprintf(
                paste0(
                  "if (!is.null(%s) && !soap_is_nil(%s) && ",
                  "!(is.atomic(%s) && length(%s) == 1L && is.na(%s))) %s <- match.arg(%s, %s)"
                ),
                arg_name,
                arg_name,
                arg_name,
                arg_name,
                arg_name,
                arg_name,
                arg_name,
                choices_vec
              )

              doc_str <- paste("Create Enum", .y)

              list(
                name = private$escape_r_string(.y),
                r_name = private$quote_r_ident(.y),
                doc = doc_str,
                param_docs_str = sprintf("#' @param %s One of: %s", arg_name, vals_str),
                args = paste0(arg_name, " = NA"),
                attr_names = NULL,
                has_attrs = FALSE,
                body = arg_name,
                validation_code = validation_code,
                is_complex = FALSE
              )
            } else {
              arg_name <- "value"
              doc_str <- paste("Create", .y)

              list(
                name = private$escape_r_string(.y),
                r_name = private$quote_r_ident(.y),
                doc = doc_str,
                param_docs_str = sprintf("#' @param %s The value.", arg_name),
                args = paste0(arg_name, " = NA"),
                attr_names = NULL,
                has_attrs = FALSE,
                body = arg_name,
                validation_code = NULL,
                is_complex = FALSE
              )
            }
          } else {
            NULL
          }
        }
      )

      # drop nulls and names
      type_list <- purrr::set_names(purrr::compact(type_list), NULL)

      # set last element flag for whisker
      if (length(type_list) > 0) {
        type_list[[length(type_list)]]$last <- TRUE
      }

      return(list(types = type_list, has_types = length(type_list) > 0L))
    },
    collect_all_operations = function() {
      all_ops <- list()
      for (svc in self$wsdl$get_services()) {
        for (port in svc$ports) {
          ops <- self$wsdl$get_operations(port$binding)
          for (op_name in names(ops)) {
            if (is.null(all_ops[[op_name]])) {
              all_ops[[op_name]] <- ops[[op_name]]
            }
          }
        }
      }
      all_ops
    },
    get_detached_docs_view_model = function() {
      all_ops <- private$collect_all_operations()
      types <- self$wsdl$get_type_definitions()

      # We want to generate Roxygen documentation for each operation
      # But independent of the client class (so users can read help easily)

      op_list <- purrr::imap(all_ops, function(op, name) {
        doc <- op$documentation %||% paste("Calling operation", name)

        args_info <- private$process_operation_args(name, op, types)

        usage_doc <- paste0(private$quote_r_ident(name), "(", args_info$args, ")")

        list(
          name = name,
          title = doc,
          usage_doc = usage_doc,
          param_docs_str = args_info$param_docs_str,
          alias = name
        )
      })

      op_list <- purrr::set_names(op_list, NULL)

      list(detached_docs = op_list)
    },
    get_client_view_model = function() {
      all_ops <- private$collect_all_operations()
      types <- self$wsdl$get_type_definitions()
      tns <- self$wsdl$get_target_namespace()
      services_meta <- self$wsdl$get_services()
      services_meta_dump <- paste(
        trimws(capture.output(dput(services_meta))),
        collapse = "\n      "
      )

      op_list <- purrr::imap(all_ops, function(op, name) {
        doc <- op$documentation %||% paste("Call operation", name)
        input_element <- private$resolve_input_element(op, name)

        args_info <- private$process_operation_args(name, op, types)

        list(
          name = private$escape_r_string(name),
          r_name = private$quote_r_ident(name),
          input_element = private$escape_r_string(input_element),
          doc = doc,
          args = args_info$args,
          args_init = args_info$args_init,
          param_docs_str = args_info$param_docs_str,
          validation_code = args_info$validation_code,
          arg_assignments = args_info$arg_assignments,
          arg_validations = args_info$arg_validations,
          tns = tns
        )
      })

      op_list <- purrr::set_names(op_list, NULL)
      if (length(op_list) > 0) {
        op_list[[length(op_list)]]$last <- TRUE
      }

      list(
        operations = op_list,
        has_operations = length(op_list) > 0L,
        services_meta = services_meta_dump,
        tns = private$escape_r_string(tns)
      )
    },
    process_operation_args = function(op_name, op_def, types) {
      # Arguments
      # We need to look up input message -> part -> element -> complexType
      # For Document/Literal Wrapped, the input element name is usually the operation name.

      # Use input element if extracted by parser, otherwise fallback to operation name
      type_name <- private$resolve_input_element(op_def, op_name)
      op_type <- types[[type_name]]

      if (!is.null(op_type) && op_type$kind == "complex") {
        # Elements of the wrapper are the arguments
        args_vec <- c()
        validations <- c()

        process_arg <- function(elem_name, elem_def) {
          type_name <- elem_def$type
          type_def <- types[[type_name]]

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
              sprintf('"%s"', type_def$values),
              collapse = ", "
            )
            choices_vec <- sprintf("c(%s)", vals_str)
          } else if (!is.null(type_def) && type_def$kind == "complex") {
            is_complex <- TRUE
          }

          # Check optionality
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
          r_elem <- private$quote_r_ident(elem_name)

          arg_str <- r_elem
          if (default_val != "") {
            arg_str <- paste0(r_elem, " = ", default_val)
          }

          # Validation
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
                sprintf(
                  "%s <- match.arg(%s, %s)",
                  r_elem,
                  r_elem,
                  choices_vec
                )
              )
            }
          } else if (is_complex) {
            validations <<- c(
              validations,
              sprintf(
                'check_soap_type(%s, "%s", "%s")',
                r_elem,
                private$escape_r_string(type_name),
                private$escape_r_string(elem_name)
              )
            )
          }

          p_doc <- elem_def$documentation %||% paste(elem_name)

          list(
            str = arg_str,
            name = elem_name,
            doc = paste0(elem_name, " ", p_doc),
            assignment = sprintf("args[['%s']] <- %s", private$escape_r_string(elem_name), r_elem)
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

        list(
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
        )
      } else if (!is.null(op_type) && op_type$kind == "element") {
        # Simple Element Wrapper
        # The argument is the element itself
        arg_name <- op_type$name
        r_arg_name <- private$quote_r_ident(arg_name)
        doc_text <- op_type$documentation %||% paste(arg_name)

        list(
          args = sprintf("%s = NA", r_arg_name),
          args_init = "list()",
          param_docs_str = sprintf("#' @param %s %s", arg_name, doc_text),
          validation_code = NULL,
          arg_assignments = sprintf("args[['%s']] <- %s", private$escape_r_string(arg_name), r_arg_name),
          arg_validations = NULL
        )
      } else {
        # Fallback
        list(
          args = "...",
          args_init = "list(...)",
          param_docs_str = "#' @param ... Additional arguments.",
          validation_code = NULL,
          arg_assignments = NULL,
          arg_validations = NULL
        )
      }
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
#'   \code{cache_ttl}, \code{force_refresh}) and/or
#'   \code{Generator$generate_package()} (\code{author}, \code{email},
#'   \code{license_holder}).
#' @return Invisibly returns the generated package directory path.
#' @export
soap_generate <- function(wsdl, path, package_name, ...) {
  dots <- list(...)
  parser_arg_names <- c(
    "schema_loader", "config", "fetcher", "cache_dir", "cache_ttl", "force_refresh"
  )
  gen_arg_names <- c("author", "email", "license_holder")

  if (length(dots) > 0L) {
    dot_names <- names(dots)
    if (is.null(dot_names) || any(!nzchar(dot_names))) {
      stop("All optional arguments in ... passed to soap_generate() must be named", call. = FALSE)
    }
    unknown <- setdiff(dot_names, c(parser_arg_names, gen_arg_names))
    if (length(unknown) > 0L) {
      stop(
        sprintf(
          "Unknown argument(s) passed to soap_generate(): %s",
          paste(unknown, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }

  parser_args <- dots[intersect(names(dots), parser_arg_names)]
  if (inherits(wsdl, "WSDLParser")) {
    if (length(parser_args) > 0L) {
      stop(
        sprintf(
          "Cannot pass WSDLParser option(s) (%s) when `wsdl` is already a WSDLParser instance",
          paste(names(parser_args), collapse = ", ")
        ),
        call. = FALSE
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
      force_refresh = if ("force_refresh" %in% names(dots)) dots[["force_refresh"]] else FALSE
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
