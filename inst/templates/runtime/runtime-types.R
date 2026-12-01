soap_is_subtype <- function(actual_type, expected_type, schema) {
  if (identical(actual_type, expected_type)) {
    return(TRUE)
  }
  if (
    is.null(schema) ||
      is.null(actual_type) ||
      is.null(expected_type) ||
      !nzchar(actual_type) ||
      !nzchar(expected_type)
  ) {
    return(FALSE)
  }
  cur <- actual_type
  visited <- character(0)
  while (!is.null(cur) && !is.na(cur) && nzchar(cur) && !cur %in% visited) {
    visited <- c(visited, cur)
    tdef <- schema[[cur]]
    if (is.null(tdef) || is.null(tdef$base) || is.na(tdef$base) || !nzchar(tdef$base)) {
      return(FALSE)
    }
    base_name <- gsub("^.*:", "", tdef$base)
    if (identical(base_name, expected_type)) {
      return(TRUE)
    }
    cur <- base_name
  }
  FALSE
}

soap_parse_xsd_date <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(as.Date(NA))
  }
  if (inherits(val, "Date")) {
    return(val)
  }
  vals <- as.character(val)
  parsed <- vapply(
    vals,
    function(s) {
      if (is.na(s)) {
        return(NA_real_)
      }
      s <- trimws(s)
      if (!nzchar(s)) {
        return(NA_real_)
      }
      s <- sub("(Z|[+-][0-9]{2}:?[0-9]{2})$", "", s, ignore.case = TRUE)
      d <- tryCatch(as.Date(s, format = "%Y-%m-%d"), error = function(e) as.Date(NA))
      as.numeric(d)
    },
    numeric(1),
    USE.NAMES = FALSE
  )
  as.Date(parsed, origin = "1970-01-01")
}

soap_parse_xsd_datetime <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  if (inherits(val, "POSIXt")) {
    out <- as.POSIXct(val)
    attr(out, "tzone") <- "UTC"
    return(out)
  }
  vals <- as.character(val)
  parsed <- vapply(
    vals,
    function(s) {
      if (is.na(s)) {
        return(NA_real_)
      }
      s <- trimws(s)
      if (!nzchar(s)) {
        return(NA_real_)
      }
      offset_sec <- 0
      if (grepl("[Zz]$", s)) {
        s <- sub("[Zz]$", "", s)
      } else if (grepl("([+-])([0-9]{2}):?([0-9]{2})$", s)) {
        m <- regexec("([+-])([0-9]{2}):?([0-9]{2})$", s)
        parts <- regmatches(s, m)[[1]]
        sign <- if (parts[2] == "-") -1 else 1
        offset_sec <- sign * (as.numeric(parts[3]) * 3600 + as.numeric(parts[4]) * 60)
        s <- sub("([+-])([0-9]{2}):?([0-9]{2})$", "", s)
      }
      dt <- as.POSIXct(s, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
      if (is.na(dt)) {
        dt <- as.POSIXct(s, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
      }
      if (is.na(dt)) {
        return(NA_real_)
      }
      as.numeric(dt) - offset_sec
    },
    numeric(1),
    USE.NAMES = FALSE
  )
  as.POSIXct(parsed, origin = "1970-01-01", tz = "UTC")
}

soap_parse_nonneg_integer <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(NA_integer_)
  }
  if (inherits(val, "integer64")) {
    return(val)
  }
  parsed_int <- suppressWarnings(as.integer(val))
  non_na_input <- !is.na(val) & nzchar(trimws(as.character(val)))
  if (any(non_na_input & is.na(parsed_int))) {
    return(bit64::as.integer64(val))
  }
  parsed_int
}

soap_convert_builtin_type <- function(val, type_name) {
  local_type <- gsub("^.*:", "", type_name)
  if (is.list(val)) {
    primitive_types <- c(
      "int", "integer", "long", "short", "byte",
      "unsignedInt", "unsignedLong", "unsignedShort", "unsignedByte",
      "nonNegativeInteger", "positiveInteger",
      "decimal", "float", "double", "boolean", "string",
      "date", "dateTime", "base64Binary"
    )
    if (local_type %in% primitive_types) {
      val <- unlist(val)
    } else {
      return(val)
    }
  }

  switch(
    local_type,
    "int" = as.integer(val),
    "integer" = as.integer(val),
    "long" = bit64::as.integer64(val),
    "short" = as.integer(val),
    "byte" = as.integer(val),
    "unsignedByte" = as.integer(val),
    "unsignedShort" = as.integer(val),
    "unsignedInt" = bit64::as.integer64(val),
    "unsignedLong" = bit64::as.integer64(val),
    "nonNegativeInteger" = soap_parse_nonneg_integer(val),
    "positiveInteger" = soap_parse_nonneg_integer(val),
    "decimal" = as.numeric(val),
    "float" = as.numeric(val),
    "double" = as.numeric(val),
    "boolean" = {
      if (is.null(val) || length(val) == 0L) {
        NA
      } else if (is.logical(val)) {
        val
      } else {
        val_chr <- tolower(trimws(as.character(val)))
        res <- rep(FALSE, length(val_chr))
        res[is.na(val)] <- NA
        res[!is.na(val) & (val_chr == "true" | val_chr == "1")] <- TRUE
        res
      }
    },
    "string" = as.character(val),
    "date" = soap_parse_xsd_date(val),
    "dateTime" = soap_parse_xsd_datetime(val),
    "base64Binary" = soap_base64_decode(val),
    val
  )
}
