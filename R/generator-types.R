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

gen_sanitize_roxygen_text <- function(text, multiline = FALSE) {
  if (is.null(text) || length(text) != 1L || is.na(text)) {
    return("")
  }
  out <- as.character(text)
  out <- gsub("\r\n|\r", "\n", out)
  out <- trimws(out)
  if (!nzchar(out)) {
    return("")
  }
  out <- gsub("\\", "\\\\", out, fixed = TRUE)
  out <- gsub("@", "@@", out, fixed = TRUE)
  out <- gsub("{", "\\{", out, fixed = TRUE)
  out <- gsub("}", "\\}", out, fixed = TRUE)
  if (isTRUE(multiline)) {
    gsub("\n[ \t]*", "\n    #' ", out)
  } else {
    gsub("\n[ \t]*", " ", out)
  }
}

gen_factory_reserved_names <- function() {
  c("initialize", "print", "list_namespaces", "describe_type", "clone", ".__enclos_env__")
}

gen_disambiguate_member_name <- function(name, used_names, suffix = "_op") {
  base_cand <- paste0(name, suffix)
  cand <- base_cand
  idx <- 2L
  while (cand %in% used_names) {
    cand <- paste0(base_cand, "_", idx)
    idx <- idx + 1L
  }
  cand
}

gen_derive_ns_slug <- function(ns_uri, reg) {
  if (!soap_is_nonempty_scalar(ns_uri)) {
    return("ns")
  }
  pfx <- soap_preferred_ns_prefix(ns_uri, reg)
  if (soap_is_nonempty_scalar(pfx)) {
    slug <- gsub("[^A-Za-z0-9_]+", "_", pfx)
    slug <- gsub("^_+|_+$", "", slug)
    if (nzchar(slug)) {
      return(slug)
    }
  }
  parts <- unlist(strsplit(as.character(ns_uri), "[:/#]+"), use.names = FALSE)
  parts <- parts[nzchar(parts)]
  raw_seg <- if (length(parts) > 0L) utils::tail(parts, 1L) else "ns"
  slug <- gsub("[^A-Za-z0-9_]+", "_", raw_seg)
  slug <- gsub("^_+|_+$", "", slug)
  if (!nzchar(slug) || grepl("^[0-9]", slug)) {
    slug <- paste0("ns_", slug)
  }
  slug
}

gen_build_types_view_model <- function(types) {
  reg <- soap_as_registry(types)
  raw_cands <- soap_collect_candidates(reg, prefer_elements = FALSE)
  entries <- list()
  seen_keys <- character(0)
  for (c in raw_cands) {
    if (!c$key %in% seen_keys) {
      seen_keys <- c(seen_keys, c$key)
      entries[[length(entries) + 1L]] <- c
    }
  }

  local_names <- if (length(entries) > 0L) vapply(entries, `[[`, character(1), "local") else character(0)
  local_counts <- if (length(local_names) > 0L) table(local_names) else table(character(0))

  ctor_names <- character(length(entries))
  used_ctors <- gen_factory_reserved_names()
  type_renames <- character(0)
  # Reserve unambiguous names first so colliding prefixed names never steal a bare slot
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    if (local_counts[[e$local]] == 1L) {
      if (e$local %in% used_ctors) {
        renamed <- gen_disambiguate_member_name(e$local, used_ctors, suffix = "_type")
        type_renames[[e$local]] <- renamed
        ctor_names[[i]] <- renamed
        used_ctors <- c(used_ctors, renamed)
      } else {
        ctor_names[[i]] <- e$local
        used_ctors <- c(used_ctors, e$local)
      }
    }
  }
  if (length(type_renames) > 0L) {
    pairs <- paste(sprintf("'%s' -> '%s'", names(type_renames), unname(type_renames)), collapse = ", ")
    cli::cli_warn(soap_escape_cli_braces(sprintf(
      "Renamed TypeFactory constructor(s) colliding with R6 members: %s.",
      pairs
    )))
  }
  for (i in seq_along(entries)) {
    e <- entries[[i]]
    if (nzchar(ctor_names[[i]])) {
      next
    }
    slug <- gen_derive_ns_slug(e$ns, reg)
    base_cand <- paste0(slug, "_", e$local)
    cand <- base_cand
    suffix <- 2L
    while (cand %in% used_ctors) {
      cand <- paste0(base_cand, "_", suffix)
      suffix <- suffix + 1L
    }
    ctor_names[[i]] <- cand
    used_ctors <- c(used_ctors, cand)
  }

  process_attribute <- function(attr) {
    default_val <- "NA"
    doc_text <- gen_sanitize_roxygen_text(attr$documentation %||% paste("Attribute", attr$name))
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
    doc_text <- gen_sanitize_roxygen_text(el_doc %||% paste(el_type))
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
    entries,
    function(entry, idx) {
      .x <- entry$def
      local_name <- entry$local
      type_ns <- entry$ns
      ctor_name <- ctor_names[[idx]]
      is_colliding <- local_counts[[local_name]] > 1L
      ns_doc_suffix <- if (is_colliding && soap_is_nonempty_scalar(type_ns)) {
        sprintf(" (namespace: %s)", type_ns)
      } else {
        ""
      }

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
            type_override = .x$base_qname %||% .x$base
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

        doc_str <- gen_sanitize_roxygen_text(
          .x$documentation %||% paste0("Constructor for ", local_name, ns_doc_suffix),
          multiline = TRUE
        )
        validations <- c()

        process_enum <- function(item, item_def) {
          enum_def <- if (!is.null(item$type_override)) {
            list(type = item$type_override)
          } else {
            item_def
          }
          choices <- soap_enum_choices(enum_def, reg)
          if (!is.null(choices) && length(choices) > 0L) {
            vals_str <- paste(
              sprintf('"%s"', gen_escape_r_string(choices)),
              collapse = ", "
            )
            choices_vec <- sprintf("c(%s)", vals_str)
            r_item_name <- gen_quote_r_ident(item$name)

            if (soap_item_is_required(item_def)) {
              item$arg <- r_item_name
            } else {
              item$arg <- sprintf("%s = NA", r_item_name)
            }
            validations <<- c(
              validations,
              sprintf(
                'soap_validate_enum(%s, %s, "%s")',
                r_item_name,
                choices_vec,
                gen_escape_r_string(item$name)
              )
            )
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
          key = gen_escape_r_string(entry$key),
          name = gen_escape_r_string(local_name),
          ctor_name = gen_escape_r_string(ctor_name),
          r_name = gen_quote_r_ident(ctor_name),
          soap_ns = gen_escape_r_string(type_ns %||% ""),
          has_ns = soap_is_nonempty_scalar(type_ns),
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
        arg_name <- .x$name %||% local_name
        r_arg_name <- gen_quote_r_ident(arg_name)
        doc_str <- gen_sanitize_roxygen_text(
          .x$documentation %||% paste0("Create ", local_name, ns_doc_suffix),
          multiline = TRUE
        )

        list(
          key = gen_escape_r_string(entry$key),
          name = gen_escape_r_string(local_name),
          ctor_name = gen_escape_r_string(ctor_name),
          r_name = gen_quote_r_ident(ctor_name),
          soap_ns = gen_escape_r_string(type_ns %||% ""),
          has_ns = soap_is_nonempty_scalar(type_ns),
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
            'soap_validate_enum(%s, %s, "%s")',
            arg_name,
            choices_vec,
            gen_escape_r_string(local_name)
          )

          list(
            key = gen_escape_r_string(entry$key),
            name = gen_escape_r_string(local_name),
            ctor_name = gen_escape_r_string(ctor_name),
            r_name = gen_quote_r_ident(ctor_name),
            soap_ns = gen_escape_r_string(type_ns %||% ""),
            has_ns = soap_is_nonempty_scalar(type_ns),
            doc = paste0("Create Enum ", local_name, ns_doc_suffix),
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
            key = gen_escape_r_string(entry$key),
            name = gen_escape_r_string(local_name),
            ctor_name = gen_escape_r_string(ctor_name),
            r_name = gen_quote_r_ident(ctor_name),
            soap_ns = gen_escape_r_string(type_ns %||% ""),
            has_ns = soap_is_nonempty_scalar(type_ns),
            doc = paste0("Create ", local_name, ns_doc_suffix),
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
