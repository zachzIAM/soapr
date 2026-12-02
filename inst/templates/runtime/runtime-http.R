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

soap_build_request <- function(
  url,
  action = "",
  soap_version = "1.1",
  body_xml = "",
  config = NULL,
  call = parent.frame()
) {
  action_val <- if (is.null(action) || length(action) != 1L || is.na(action)) "" else action
  ct <- soap_content_type(action = action_val, soap_version = soap_version)

  req <- httr2::request(url)
  req <- httr2::req_method(req, "POST")
  if (identical(soap_version, "1.2")) {
    req <- httr2::req_headers(req, "Content-Type" = ct)
  } else {
    req <- httr2::req_headers(req, SOAPAction = action_val, "Content-Type" = ct)
  }
  req <- httr2::req_body_raw(req, body_xml, type = ct)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)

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

  body_text <- httr2::resp_body_string(response, encoding = "UTF-8")
  if (is.null(body_text) || length(body_text) == 0L || is.na(body_text[[1]]) || !nzchar(trimws(body_text[[1]]))) {
    return(NULL)
  }

  tryCatch(
    xml2::read_xml(body_text[[1]]),
    error = function(e) {
      soap_abort_response(
        "Failed to parse HTTP response body as XML.",
        parent = e,
        call = call
      )
    }
  )
}
