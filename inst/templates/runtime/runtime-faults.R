soap_escape_cli_braces <- function(x) {
  nms <- names(x)
  out <- gsub("{", "{{", as.character(x), fixed = TRUE)
  out <- gsub("}", "}}", out, fixed = TRUE)
  names(out) <- nms
  out
}

soap_abort <- function(
  message,
  class = NULL,
  ...,
  call = parent.frame(),
  .envir = parent.frame()
) {
  cls <- unique(c(class, "soapr_error"))
  cli::cli_abort(
    message = message,
    class = cls,
    ...,
    call = call,
    .envir = .envir
  )
}

soap_abort_type <- function(
  message,
  type_name = NULL,
  namespaces = NULL,
  ...,
  call = parent.frame(),
  .envir = parent.frame()
) {
  soap_abort(
    message = message,
    class = "soap_type_error",
    type_name = type_name,
    namespaces = namespaces,
    ...,
    call = call,
    .envir = .envir
  )
}

soap_abort_wsdl <- function(
  message,
  ...,
  call = parent.frame(),
  .envir = parent.frame()
) {
  soap_abort(
    message = message,
    class = "soap_wsdl_error",
    ...,
    call = call,
    .envir = .envir
  )
}

soap_abort_response <- function(
  message,
  ...,
  call = parent.frame(),
  .envir = parent.frame()
) {
  soap_abort(
    message = message,
    class = "soap_response_error",
    ...,
    call = call,
    .envir = .envir
  )
}

soap_abort_fault <- function(
  code = NA_character_,
  reason = NA_character_,
  detail = NULL,
  detail_xml = NULL,
  subcode = NULL,
  soap_version = NA_character_,
  call = parent.frame()
) {
  is_present <- function(x) {
    !is.null(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }
  code_str <- if (!is.null(code) && length(code) == 1L && !is.na(code)) as.character(code) else "NA"
  reason_str <- if (!is.null(reason) && length(reason) == 1L && !is.na(reason)) as.character(reason) else "NA"
  bullets <- character(0)
  if (is_present(detail)) {
    bullets <- c(bullets, "x" = paste0("Detail: ", detail))
  }
  if (is_present(subcode)) {
    bullets <- c(bullets, "i" = paste0("Subcode: ", subcode))
  }
  if (is_present(soap_version)) {
    bullets <- c(bullets, "i" = paste0("SOAP version: ", soap_version))
  }

  soap_abort(
    soap_escape_cli_braces(c(sprintf("SOAP Fault: [%s] %s", code_str, reason_str), bullets)),
    class = "soap_fault",
    code = code,
    subcode = subcode,
    reason = reason,
    detail = detail,
    detail_xml = detail_xml,
    soap_version = soap_version,
    call = call
  )
}

soap_parse_fault <- function(fault_node, ns = NULL) {
  code_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Code']")
  reason_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Reason']")
  detail_node_12 <- xml2::xml_find_first(fault_node, "./*[local-name()='Detail']")

  code_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='faultcode']")
  reason_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='faultstring']")
  detail_node_11 <- xml2::xml_find_first(fault_node, "./*[local-name()='detail']")

  ns_uris <- if (!is.null(ns)) unname(as.character(ns)) else character(0)
  is_12_struct <- !is_xml_missing(code_node_12) ||
    !is_xml_missing(reason_node_12) ||
    !is_xml_missing(detail_node_12)
  is_11_struct <- !is_xml_missing(code_node_11) ||
    !is_xml_missing(reason_node_11) ||
    !is_xml_missing(detail_node_11)

  soap_version <- if (is_12_struct) {
    "1.2"
  } else if (is_11_struct) {
    "1.1"
  } else if ("http://www.w3.org/2003/05/soap-envelope" %in% ns_uris) {
    "1.2"
  } else if ("http://schemas.xmlsoap.org/soap/envelope/" %in% ns_uris) {
    "1.1"
  } else {
    NA_character_
  }

  subcode <- NULL
  if (!is_xml_missing(code_node_12)) {
    val_node <- xml2::xml_find_first(code_node_12, "./*[local-name()='Value']")
    code <- if (!is_xml_missing(val_node)) {
      trimws(xml2::xml_text(val_node))
    } else {
      trimws(xml2::xml_text(code_node_12))
    }
    subcode_node <- xml2::xml_find_first(code_node_12, "./*[local-name()='Subcode']")
    if (!is_xml_missing(subcode_node)) {
      sub_val_node <- xml2::xml_find_first(subcode_node, "./*[local-name()='Value']")
      sub_txt <- if (!is_xml_missing(sub_val_node)) {
        trimws(xml2::xml_text(sub_val_node))
      } else {
        trimws(xml2::xml_text(subcode_node))
      }
      if (!is.na(sub_txt) && nzchar(sub_txt)) {
        subcode <- sub_txt
      }
    }
  } else if (!is_xml_missing(code_node_11)) {
    code <- trimws(xml2::xml_text(code_node_11))
  } else {
    code <- NA_character_
  }

  if (!is_xml_missing(reason_node_12)) {
    text_nodes <- xml2::xml_find_all(reason_node_12, "./*[local-name()='Text']")
    if (length(text_nodes) > 0L) {
      langs <- xml2::xml_attr(text_nodes, "lang")
      en_idx <- which(!is.na(langs) & grepl("^en($|-)", langs, ignore.case = TRUE))
      chosen <- if (length(en_idx) > 0L) text_nodes[[en_idx[1]]] else text_nodes[[1]]
      reason <- trimws(xml2::xml_text(chosen))
    } else {
      reason <- trimws(xml2::xml_text(reason_node_12))
    }
  } else if (!is_xml_missing(reason_node_11)) {
    reason <- trimws(xml2::xml_text(reason_node_11))
  } else {
    reason <- NA_character_
  }

  detail_node <- if (!is_xml_missing(detail_node_11)) detail_node_11 else detail_node_12
  detail <- NULL
  detail_xml <- NULL
  if (!is_xml_missing(detail_node)) {
    detail_xml <- detail_node
    detail_txt <- trimws(xml2::xml_text(detail_node))
    if (!is.na(detail_txt) && nzchar(detail_txt)) {
      detail <- detail_txt
    }
  }

  list(
    code = code,
    subcode = subcode,
    reason = reason,
    detail = detail,
    detail_xml = detail_xml,
    soap_version = soap_version
  )
}

soap_handle_fault <- function(
  response,
  doc = NULL,
  deserialize_fn = soap_deserialize_response,
  call = parent.frame()
) {
  if (is.null(doc)) {
    doc <- tryCatch(
      deserialize_fn(response),
      error = function(e) NULL
    )
  }

  if (is.null(doc)) {
    httr2::resp_check_status(response)
    return(invisible(NULL))
  }

  ns <- xml2::xml_ns(doc)
  env_ns_pred <- paste0(
    "(namespace-uri()='http://schemas.xmlsoap.org/soap/envelope/' or ",
    "namespace-uri()='http://www.w3.org/2003/05/soap-envelope')"
  )
  fault_xpath <- paste0(
    "/*[local-name()='Envelope' and ", env_ns_pred, "]",
    "/*[local-name()='Body' and ", env_ns_pred, "]",
    "/*[local-name()='Fault' and ", env_ns_pred, "]"
  )
  fault_node <- xml2::xml_find_first(doc, fault_xpath)

  if (is_xml_missing(fault_node)) {
    fault_node <- xml2::xml_find_first(
      doc,
      paste0("/*[local-name()='Fault' and ", env_ns_pred, "]")
    )
  }

  if (!is_xml_missing(fault_node)) {
    fault <- soap_parse_fault(fault_node, ns = ns)
    soap_abort_fault(
      code = fault$code,
      reason = fault$reason,
      detail = fault$detail,
      detail_xml = fault$detail_xml,
      subcode = fault$subcode,
      soap_version = fault$soap_version,
      call = call
    )
  }

  httr2::resp_check_status(response)
  invisible(NULL)
}
