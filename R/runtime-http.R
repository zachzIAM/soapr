soap_envelope_ns <- function(soap_version = "1.1") {
  if (identical(soap_version, "1.2")) {
    "http://www.w3.org/2003/05/soap-envelope"
  } else {
    "http://schemas.xmlsoap.org/soap/envelope/"
  }
}

soap_content_type <- function(action = "", soap_version = "1.1") {
  if (identical(soap_version, "1.2")) {
    if (!is.null(action) && length(action) == 1L && !is.na(action) && nzchar(action)) {
      sprintf('application/soap+xml; charset=utf-8; action="%s"', action)
    } else {
      "application/soap+xml; charset=utf-8"
    }
  } else {
    "text/xml; charset=utf-8"
  }
}

soap_get_header_ci <- function(headers, target_name) {
  if (is.null(headers) || length(headers) == 0L) {
    return(NULL)
  }
  hdr_names <- names(headers)
  if (is.null(hdr_names)) {
    return(NULL)
  }
  idx <- which(tolower(hdr_names) == tolower(target_name))
  if (length(idx) == 0L) {
    return(NULL)
  }
  headers[[idx[1]]]
}

soap_apply_config <- function(req, config = NULL, call = parent.frame()) {
  if (is.null(config)) {
    return(req)
  }
  if (!is.function(config) && !is.list(config)) {
    soap_abort("{.arg config} must be {.code NULL}, a function, or a list.", call = call)
  }

  if (is.function(config)) {
    req <- config(req)
    if (!inherits(req, "httr2_request")) {
      soap_abort(
        "{.arg config} modifier function must return an {.cls httr2_request} object, not {.cls {class(req)[[1]]}}.",
        call = call
      )
    }
    return(req)
  }

  if (length(config) > 0L) {
    if (!is.null(config$headers) && length(config$headers) > 0L) {
      req <- do.call(httr2::req_headers, c(list(.req = req), as.list(config$headers)))
    }
    if (!is.null(config$timeout) && length(config$timeout) == 1L && !is.na(config$timeout)) {
      req <- httr2::req_timeout(req, config$timeout)
    }
    if (!is.null(config$options) && length(config$options) > 0L) {
      req <- do.call(httr2::req_options, c(list(.req = req), as.list(config$options)))
    }
    if (!is.null(config$proxy) && length(config$proxy) > 0L) {
      req <- do.call(httr2::req_proxy, c(list(req = req), as.list(config$proxy)))
    }
    if (!is.null(config$retry) && length(config$retry) > 0L) {
      req <- do.call(httr2::req_retry, c(list(req = req), as.list(config$retry)))
    }
  }

  req
}

soap_init_cookie_jar <- function(persist_cookies = TRUE, cookie_file = NULL, call = parent.frame()) {
  if (!is.logical(persist_cookies) || length(persist_cookies) != 1L || is.na(persist_cookies)) {
    soap_abort("{.arg persist_cookies} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  if (!is.null(cookie_file)) {
    if (
      !is.character(cookie_file) ||
        length(cookie_file) != 1L ||
        is.na(cookie_file) ||
        !nzchar(trimws(cookie_file))
    ) {
      soap_abort("{.arg cookie_file} must be {.code NULL} or a non-empty file path string.", call = call)
    }
  }
  if (!isTRUE(persist_cookies)) {
    return(list(path = NULL, owned = FALSE))
  }
  if (!is.null(cookie_file)) {
    return(list(path = trimws(cookie_file), owned = FALSE))
  }
  list(
    path = tempfile("soapr_cookies_", fileext = ".txt"),
    owned = TRUE
  )
}

soap_clear_cookie_jar <- function(cookie_path) {
  if (
    !is.null(cookie_path) &&
      length(cookie_path) == 1L &&
      !is.na(cookie_path) &&
      nzchar(cookie_path) &&
      file.exists(cookie_path)
  ) {
    unlink(cookie_path)
  }
  invisible(NULL)
}

soap_log_request <- function(soap_version, endpoint, action, body_xml) {
  cli::cli_inform(c(
    "i" = paste0(
      "SOAP {soap_version} request to ",
      "{.url {if (!is.null(endpoint) && length(endpoint) == 1L && !is.na(endpoint) && nzchar(endpoint)) ",
      "endpoint else '(none)'}} ",
      "(action: {.val {if (!is.null(action) && length(action) == 1L && !is.na(action) && nzchar(action)) ",
      "action else '(none)'}})"
    ),
    "Request XML:",
    "{body_xml}"
  ))
}

soap_log_response <- function(soap_version, response, content) {
  if (inherits(content, "xml_node")) {
    cli::cli_inform(c(
      "i" = "SOAP {soap_version} response ({httr2::resp_status(response)})",
      "Response XML:",
      "{as.character(content)}"
    ))
  }
  invisible(NULL)
}

soap_validate_header <- function(header, call = parent.frame()) {
  if (inherits(header, "xml_node") || is.function(header)) {
    return(header)
  }
  soap_abort_type(
    soap_escape_cli_braces(sprintf(
      "SOAP header must be an {.cls xml_node} or a provider {.cls function}, not {.cls %s}.",
      class(header)[1L]
    )),
    call = call
  )
}

soap_materialize_headers <- function(headers, op_name = NULL, call = parent.frame()) {
  if (is.null(headers) || length(headers) == 0L) {
    return(list())
  }
  out <- list()
  for (h in headers) {
    resolved <- if (is.function(h)) {
      if (length(formals(h)) > 0L) h(op_name) else h()
    } else {
      h
    }
    if (is.null(resolved)) {
      next
    }
    items <- if (inherits(resolved, "xml_node")) {
      list(resolved)
    } else if (is.list(resolved)) {
      resolved
    } else {
      soap_abort_type(
        soap_escape_cli_braces(sprintf(
          "SOAP header provider must return an {.cls xml_node}, list of {.cls xml_node}, or NULL; got {.cls %s}.",
          class(resolved)[1L]
        )),
        call = call
      )
    }
    for (item in items) {
      if (is.null(item)) {
        next
      }
      if (!inherits(item, "xml_node")) {
        soap_abort_type(
          soap_escape_cli_braces(sprintf(
            "SOAP header must be an {.cls xml_node}, got {.cls %s}.",
            class(item)[1L]
          )),
          call = call
        )
      }
      out[[length(out) + 1L]] <- item
    }
  }
  out
}

soap_build_request <- function(
  url,
  action = "",
  soap_version = "1.1",
  body_xml = "",
  config = NULL,
  cookie_path = NULL,
  call = parent.frame()
) {
  action_val <- if (is.null(action) || length(action) != 1L || is.na(action)) "" else action
  ct <- soap_content_type(action = action_val, soap_version = soap_version)

  req <- httr2::request(url)
  req <- httr2::req_method(req, "POST")
  if (identical(soap_version, "1.2")) {
    req <- httr2::req_headers(req, "Content-Type" = ct)
  } else {
    soap_action_hdr <- if (grepl('^".*"$', action_val)) {
      action_val
    } else {
      sprintf('"%s"', action_val)
    }
    req <- httr2::req_headers(req, SOAPAction = soap_action_hdr, "Content-Type" = ct)
  }
  req <- httr2::req_body_raw(req, body_xml, type = ct)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  if (!is.null(cookie_path) && length(cookie_path) == 1L && !is.na(cookie_path) && nzchar(cookie_path)) {
    req <- httr2::req_cookie_preserve(req, cookie_path)
  }

  soap_apply_config(req, config, call = call)
}

soap_deserialize_response <- function(response, call = parent.frame()) {
  content_type <- httr2::resp_header(response, "Content-Type")
  if (
    !is.null(content_type) &&
      length(content_type) > 0L &&
      !is.na(content_type[[1]]) &&
      nzchar(trimws(content_type[[1]])) &&
      !grepl("xml", content_type[[1]], ignore.case = TRUE)
  ) {
    soap_abort_response(
      "Response is not XML (got Content-Type {.val {content_type[[1]]}}).",
      call = call
    )
  }

  if (!httr2::resp_has_body(response)) {
    return(NULL)
  }

  body_raw <- httr2::resp_body_raw(response)
  ws_bytes <- as.raw(c(0x20, 0x09, 0x0a, 0x0d))
  if (length(body_raw) == 0L || (body_raw[[1L]] %in% ws_bytes && all(body_raw %in% ws_bytes))) {
    return(NULL)
  }

  tryCatch(
    xml2::read_xml(body_raw),
    error = function(e) {
      soap_abort_response(
        "Failed to parse HTTP response body as XML.",
        parent = e,
        call = call
      )
    }
  )
}
