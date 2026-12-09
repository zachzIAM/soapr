wsdl_normalize_cache_dir <- function(cache_dir, call = parent.frame()) {
  if (is.null(cache_dir)) {
    return(NULL)
  }
  if (is.logical(cache_dir) && length(cache_dir) == 1L && !is.na(cache_dir)) {
    if (isTRUE(cache_dir)) {
      return(tools::R_user_dir("soapr", which = "cache"))
    }
    return(NULL)
  }
  if (
    is.character(cache_dir) &&
      length(cache_dir) == 1L &&
      !is.na(cache_dir) &&
      nzchar(trimws(cache_dir))
  ) {
    return(trimws(cache_dir))
  }
  soap_abort(
    "{.arg cache_dir} must be {.code NULL}, {.code FALSE}, {.code TRUE}, or a non-empty file path string.",
    call = call
  )
}

wsdl_normalize_schema_key <- function(uri) {
  if (is.null(uri) || length(uri) == 0L || is.na(uri)) {
    return("")
  }
  uri <- trimws(as.character(uri))
  if (grepl("^https?://", uri, ignore.case = TRUE)) {
    return(sub("#.*$", "", uri))
  }
  local_path <- sub("^file://", "", uri)
  normalizePath(local_path, winslash = "/", mustWork = FALSE)
}

wsdl_resolve_schema_location <- function(location, base_uri) {
  if (is.null(location) || is.na(location) || !nzchar(trimws(location))) {
    return(NULL)
  }
  location <- trimws(location)
  if (grepl("^https?://", location, ignore.case = TRUE)) {
    return(location)
  }
  if (
    !is.null(base_uri) &&
      length(base_uri) == 1L &&
      !is.na(base_uri) &&
      grepl("^https?://", base_uri, ignore.case = TRUE)
  ) {
    return(xml2::url_absolute(location, base_uri))
  }
  if (grepl("^file://", location, ignore.case = TRUE)) {
    return(wsdl_normalize_schema_key(location))
  }
  if (grepl("^(/|[A-Za-z]:[/\\\\])", location)) {
    return(wsdl_normalize_schema_key(location))
  }
  base_dir <- if (!is.null(base_uri) && length(base_uri) == 1L && !is.na(base_uri)) {
    dirname(sub("^file://", "", base_uri))
  } else {
    "."
  }
  wsdl_normalize_schema_key(file.path(base_dir, location))
}

wsdl_is_remote_url <- function(uri) {
  !is.null(uri) &&
    length(uri) == 1L &&
    !is.na(uri) &&
    grepl("^https?://", trimws(as.character(uri)), ignore.case = TRUE)
}

wsdl_get_cache_file <- function(uri, cache_dir) {
  if (is.null(cache_dir) || !wsdl_is_remote_url(uri)) {
    return(NULL)
  }
  key <- wsdl_normalize_schema_key(uri)
  tmp <- tempfile("soapr_cache_key_")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(charToRaw(enc2utf8(key)), tmp)
  hash <- unname(tools::md5sum(tmp))
  file.path(cache_dir, paste0(hash, ".xml"))
}

wsdl_read_cached_doc <- function(cache_file, cache_ttl = Inf, force_refresh = FALSE) {
  if (is.null(cache_file) || isTRUE(force_refresh) || !file.exists(cache_file)) {
    return(NULL)
  }
  if (is.finite(cache_ttl)) {
    mtime <- file.info(cache_file)$mtime
    age_sec <- as.numeric(difftime(Sys.time(), mtime, units = "secs"))
    if (is.na(mtime) || is.na(age_sec) || age_sec > cache_ttl) {
      return(NULL)
    }
  }
  tryCatch(
    xml2::read_xml(cache_file),
    error = function(e) {
      unlink(cache_file)
      NULL
    }
  )
}

wsdl_write_cached_bytes <- function(cache_file, raw_bytes, call = parent.frame()) {
  if (is.null(cache_file) || is.null(raw_bytes) || length(raw_bytes) == 0L) {
    return(invisible(NULL))
  }
  cache_parent <- dirname(cache_file)
  if (!dir.exists(cache_parent)) {
    created <- dir.create(cache_parent, recursive = TRUE, showWarnings = FALSE)
    if (!created && !dir.exists(cache_parent)) {
      soap_abort_wsdl("Failed to create cache directory {.path {cache_parent}}.", call = call)
    }
  }
  tmp <- tempfile("soapr_cache_", tmpdir = cache_parent, fileext = ".tmp")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(raw_bytes, tmp)
  renamed <- suppressWarnings(file.rename(tmp, cache_file))
  if (!isTRUE(renamed)) {
    copied <- suppressWarnings(file.copy(tmp, cache_file, overwrite = TRUE))
    if (!isTRUE(copied)) {
      cli::cli_warn(
        "Failed to write WSDL/schema cache file {.path {cache_file}}.",
        class = "soapr_cache_write_warning"
      )
    }
  }
  invisible(NULL)
}

wsdl_parse_xml_payload <- function(res, call = parent.frame()) {
  if (inherits(res, "httr2_response")) {
    tryCatch(
      httr2::resp_check_status(res),
      error = function(e) {
        soap_abort_wsdl("HTTP error while fetching XML.", parent = e, call = call)
      }
    )
    if (!httr2::resp_has_body(res)) {
      soap_abort_wsdl("Empty HTTP response body while fetching XML.", call = call)
    }
    raw_body <- httr2::resp_body_raw(res)
    if (length(raw_body) == 0L || all(raw_body %in% charToRaw(" \t\r\n"))) {
      soap_abort_wsdl("Empty HTTP response body while fetching XML.", call = call)
    }
    doc <- tryCatch(
      xml2::read_xml(raw_body),
      error = function(e) {
        soap_abort_wsdl("Failed to parse HTTP response body as XML.", parent = e, call = call)
      }
    )
    return(list(doc = doc, raw = raw_body))
  }
  if (inherits(res, "xml_document")) {
    raw_body <- charToRaw(enc2utf8(as.character(res)))
    return(list(doc = res, raw = raw_body))
  }
  if (is.character(res) && length(res) > 0L) {
    txt <- paste(res, collapse = "\n")
    if (!nzchar(trimws(txt))) {
      soap_abort_wsdl("Empty XML string returned while fetching XML.", call = call)
    }
    doc <- tryCatch(
      xml2::read_xml(txt),
      error = function(e) {
        soap_abort_wsdl("Failed to parse XML string.", parent = e, call = call)
      }
    )
    return(list(doc = doc, raw = charToRaw(enc2utf8(txt))))
  }
  soap_abort_wsdl("Unexpected response returned when fetching XML.", call = call)
}

wsdl_fetch_remote_doc <- function(
  uri,
  config = NULL,
  fetcher = NULL,
  cache_dir = NULL,
  cache_ttl = Inf,
  force_refresh = FALSE,
  default_timeout = 10,
  check_cache = TRUE,
  verbose = FALSE,
  call = parent.frame()
) {
  uri <- trimws(as.character(uri))
  cache_file <- wsdl_get_cache_file(uri, cache_dir)
  if (check_cache) {
    cached_doc <- wsdl_read_cached_doc(cache_file, cache_ttl = cache_ttl, force_refresh = force_refresh)
    if (!is.null(cached_doc)) {
      if (isTRUE(verbose) && !is.null(cache_file)) {
        cli::cli_inform("WSDL cache hit for {.url {uri}}.")
      }
      return(cached_doc)
    }
  }

  req <- httr2::request(uri)
  req <- httr2::req_timeout(req, default_timeout)
  req <- soap_apply_config(req, config, call = call)

  fetcher_fn <- if (is.null(fetcher)) httr2::req_perform else fetcher
  res <- fetcher_fn(req)
  parsed <- wsdl_parse_xml_payload(res, call = call)
  wsdl_write_cached_bytes(cache_file, parsed$raw, call = call)
  if (isTRUE(verbose) && !is.null(cache_file)) {
    cli::cli_inform("Fetched fresh WSDL/schema from {.url {uri}}.")
  }
  parsed$doc
}

wsdl_fetch_wsdl_doc <- function(
  path_or_url,
  schema_loader = NULL,
  config = NULL,
  fetcher = NULL,
  cache_dir = NULL,
  cache_ttl = Inf,
  force_refresh = FALSE,
  verbose = FALSE,
  call = parent.frame()
) {
  if (wsdl_is_remote_url(path_or_url)) {
    uri <- trimws(as.character(path_or_url))
    cache_file <- wsdl_get_cache_file(uri, cache_dir)
    cached_doc <- wsdl_read_cached_doc(cache_file, cache_ttl = cache_ttl, force_refresh = force_refresh)
    if (!is.null(cached_doc)) {
      if (isTRUE(verbose) && !is.null(cache_file)) {
        cli::cli_inform("WSDL cache hit for {.url {uri}}.")
      }
      return(cached_doc)
    }

    if (!is.null(schema_loader) && is.null(fetcher)) {
      res <- schema_loader(uri)
      if (!is.null(res)) {
        parsed <- wsdl_parse_xml_payload(res, call = call)
        wsdl_write_cached_bytes(cache_file, parsed$raw, call = call)
        if (isTRUE(verbose) && !is.null(cache_file)) {
          cli::cli_inform("Fetched fresh WSDL/schema from {.url {uri}}.")
        }
        return(parsed$doc)
      }
    }
    return(wsdl_fetch_remote_doc(
      uri,
      config = config,
      fetcher = fetcher,
      cache_dir = cache_dir,
      cache_ttl = cache_ttl,
      force_refresh = force_refresh,
      default_timeout = 30,
      check_cache = FALSE,
      verbose = verbose,
      call = call
    ))
  }

  tryCatch(
    xml2::read_xml(path_or_url),
    error = function(e) {
      soap_abort_wsdl("Failed to read WSDL from {.path {path_or_url}}.", parent = e, call = call)
    }
  )
}

wsdl_fetch_schema_doc <- function(
  uri,
  schema_loader = NULL,
  config = NULL,
  fetcher = NULL,
  cache_dir = NULL,
  cache_ttl = Inf,
  force_refresh = FALSE,
  verbose = FALSE
) {
  tryCatch(
    {
      if (wsdl_is_remote_url(uri)) {
        uri <- trimws(as.character(uri))
        cache_file <- wsdl_get_cache_file(uri, cache_dir)
        cached_doc <- wsdl_read_cached_doc(cache_file, cache_ttl = cache_ttl, force_refresh = force_refresh)
        if (!is.null(cached_doc)) {
          if (isTRUE(verbose) && !is.null(cache_file)) {
            cli::cli_inform("Schema cache hit for {.url {uri}}.")
          }
          return(cached_doc)
        }

        if (!is.null(schema_loader)) {
          res <- schema_loader(uri)
          if (is.null(res)) {
            return(NULL)
          }
          parsed <- wsdl_parse_xml_payload(res)
          wsdl_write_cached_bytes(cache_file, parsed$raw)
          if (isTRUE(verbose) && !is.null(cache_file)) {
            cli::cli_inform("Fetched fresh WSDL/schema from {.url {uri}}.")
          }
          return(parsed$doc)
        }

        return(wsdl_fetch_remote_doc(
          uri,
          config = config,
          fetcher = fetcher,
          cache_dir = cache_dir,
          cache_ttl = cache_ttl,
          force_refresh = force_refresh,
          default_timeout = 30,
          check_cache = FALSE,
          verbose = verbose
        ))
      }

      if (!is.null(schema_loader)) {
        res <- schema_loader(uri)
        if (is.null(res)) {
          return(NULL)
        }
        return(wsdl_parse_xml_payload(res)$doc)
      }
      if (!file.exists(uri)) {
        cli::cli_warn(
          "External schema file not found: {.path {uri}}.",
          class = "soapr_schema_fetch_warning"
        )
        return(NULL)
      }
      xml2::read_xml(uri)
    },
    error = function(e) {
      cli::cli_warn(
        soap_escape_cli_braces(sprintf(
          "Failed to fetch or parse external schema '%s': %s",
          uri,
          conditionMessage(e)
        )),
        class = "soapr_schema_fetch_warning"
      )
      NULL
    }
  )
}
