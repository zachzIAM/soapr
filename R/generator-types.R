gen_quote_r_ident <- function(name) {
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
}

gen_escape_r_string <- function(x) {
  x <- gsub("\\\\", "\\\\\\\\", x)
  x <- gsub('"', '\\\\"', x, fixed = TRUE)
  gsub("'", "\\\\'", x, fixed = TRUE)
}

gen_build_types_view_model <- function(types) {
  process_attribute <- function(attr) {
    default_val <- "NA"
    doc_text <- attr$documentation %||% paste("Attribute", attr$name)
    param_doc <- paste(attr$name, doc_text)
    r_name <- gen_quote_r_ident(attr$name)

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
    r_name <- gen_quote_r_ident(el_name)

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
          r_val_field <- gen_quote_r_ident(val_field)
          elements_handling[[val_field]] <- list(
            arg = paste(r_val_field, "= NA"),
            body = as.name(val_field),
            param_doc = sprintf("%s Text content (%s).", val_field, .x$base %||% "string"),
            name = val_field,
            type_override = .x$base
          )
        }

        body <- c(
          purrr::map(attributes_handling, ~ .x$body),
          purrr::map(elements_handling, ~ .x$body)
        )
        body <- if (length(body) > 0) {
          paste(trimws(utils::capture.output(dput(body))), collapse = " ")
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

        attr_names <- if (length(.x$attributes) > 0) {
          paste(
            trimws(utils::capture.output(dput(names(.x$attributes)))),
            collapse = " "
          )
        }

        doc_str <- .x$documentation %||% paste("Constructor for", .y)
        validations <- c()

        process_enum <- function(item, item_def) {
          type_name <- item$type_override %||% if (!is.null(item_def)) item_def$type else NULL
          if (!is.null(type_name)) {
            type_def <- types[[type_name]]
            if (
              !is.null(type_def) &&
                type_def$kind == "simple" &&
                !is.null(type_def$values)
            ) {
              vals_str <- paste(
                sprintf('"%s"', gen_escape_r_string(type_def$values)),
                collapse = ", "
              )
              choices_vec <- sprintf("c(%s)", vals_str)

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
              r_item_name <- gen_quote_r_ident(item$name)

              if (is_optional) {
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
                item$arg <- r_item_name
                validations <<- c(
                  validations,
                  sprintf("%s <- match.arg(%s, %s)", r_item_name, r_item_name, choices_vec)
                )
              }
            }
          }
          item
        }

        attributes_handling <- purrr::map(
          attributes_handling,
          function(attr) process_enum(attr, .x$attributes[[attr$name]])
        )
        elements_handling <- purrr::map(
          elements_handling,
          function(elem) process_enum(elem, .x$elements[[elem$name]])
        )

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
          name = gen_escape_r_string(.y),
          r_name = gen_quote_r_ident(.y),
          doc = doc_str,
          param_docs_str = param_docs_str,
          args = args,
          attr_names = attr_names,
          has_attrs = !is.null(attr_names),
          is_simple_content = isTRUE(.x$simple_content),
          value_field = gen_escape_r_string(val_field),
          body = body,
          validation_code = validation_code,
          is_complex = TRUE
        )
      } else if (.x$kind == "element") {
        arg_name <- .x$name
        r_arg_name <- gen_quote_r_ident(arg_name)
        doc_str <- .x$documentation %||% paste("Create", .y)

        list(
          name = gen_escape_r_string(.y),
          r_name = gen_quote_r_ident(.y),
          doc = doc_str,
          param_docs_str = sprintf("#' @param %s The value.", arg_name),
          args = paste0(r_arg_name, " = NA"),
          attr_names = NULL,
          has_attrs = FALSE,
          body = r_arg_name,
          validation_code = NULL,
          is_complex = FALSE
        )
      } else if (.x$kind == "simple") {
        if (!is.null(.x$values) && length(.x$values) > 0) {
          arg_name <- "value"
          vals_str <- paste(
            sprintf('"%s"', gen_escape_r_string(.x$values)),
            collapse = ", "
          )
          choices_vec <- sprintf("c(%s)", vals_str)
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

          list(
            name = gen_escape_r_string(.y),
            r_name = gen_quote_r_ident(.y),
            doc = paste("Create Enum", .y),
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
          list(
            name = gen_escape_r_string(.y),
            r_name = gen_quote_r_ident(.y),
            doc = paste("Create", .y),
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

  type_list <- purrr::set_names(purrr::compact(type_list), NULL)
  if (length(type_list) > 0) {
    type_list[[length(type_list)]]$last <- TRUE
  }

  list(types = type_list, has_types = length(type_list) > 0L)
}
