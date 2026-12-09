#' WS-Security Helper
#'
#' Provides methods for generating WS-Security headers including
#' \code{UsernameToken} (\code{PasswordText} and \code{PasswordDigest} with
#' \code{Nonce} and \code{Created}) and \code{wsu:Timestamp}.
#'
#' @export
WSSecurity <- R6::R6Class(
  "WSSecurity",
  public = list(
    #' @description
    #' Generate a WS-Security UsernameToken Header
    #' @param username The username.
    #' @param password The password.
    #' @param password_type The password type: \code{"PasswordText"} (default) or
    #'   \code{"PasswordDigest"}.
    #' @param nonce Optional nonce as a \code{raw} vector or single character string
    #'   (UTF-8 encoded). When \code{NULL} (default), 16 cryptographically random
    #'   bytes are generated via \code{openssl::rand_bytes()}.
    #' @param created Optional UTC creation timestamp as a \code{POSIXt} or
    #'   ISO-8601 character string. Defaults to the current UTC time formatted as
    #'   \code{\%Y-\%m-\%dT\%H:\%M:\%SZ}.
    #' @param include_nonce Logical, whether to include \code{<wsse:Nonce>}.
    #'   Defaults to \code{TRUE} for \code{"PasswordDigest"} and \code{FALSE} for
    #'   \code{"PasswordText"}.
    #' @param include_created Logical, whether to include \code{<wsu:Created>}
    #'   inside \code{<wsse:UsernameToken>}. Defaults to \code{TRUE} for
    #'   \code{"PasswordDigest"} and \code{FALSE} for \code{"PasswordText"}.
    #' @param include_timestamp Logical, whether to also include a
    #'   \code{<wsu:Timestamp>} element in \code{<wsse:Security>} (default: \code{FALSE}).
    #' @param ttl Time-to-live in seconds for \code{<wsu:Timestamp>} when
    #'   \code{include_timestamp = TRUE} (default: \code{300}).
    #' @return An \code{xml_node} representing the \code{<wsse:Security>} header.
    username_token = function(
      username,
      password,
      password_type = c("PasswordText", "PasswordDigest"),
      nonce = NULL,
      created = NULL,
      include_nonce = NULL,
      include_created = NULL,
      include_timestamp = FALSE,
      ttl = 300
    ) {
      if (!is.character(username) || length(username) != 1L || is.na(username) || !nzchar(username)) {
        soap_abort("{.arg username} must be a single non-empty character string.")
      }
      if (!is.character(password) || length(password) != 1L || is.na(password)) {
        soap_abort("{.arg password} must be a single non-NA character string.")
      }
      password_type <- match.arg(password_type)
      if (!is.logical(include_timestamp) || length(include_timestamp) != 1L || is.na(include_timestamp)) {
        soap_abort("{.arg include_timestamp} must be {.code TRUE} or {.code FALSE}.")
      }

      is_digest <- identical(password_type, "PasswordDigest")
      if (is.null(include_nonce)) {
        include_nonce <- is_digest
      }
      if (is.null(include_created)) {
        include_created <- is_digest
      }
      if (!is.logical(include_nonce) || length(include_nonce) != 1L || is.na(include_nonce)) {
        soap_abort("{.arg include_nonce} must be {.code TRUE} or {.code FALSE}.")
      }
      if (!is.logical(include_created) || length(include_created) != 1L || is.na(include_created)) {
        soap_abort("{.arg include_created} must be {.code TRUE} or {.code FALSE}.")
      }
      if (is_digest && (!include_nonce || !include_created)) {
        soap_abort(
          "{.val PasswordDigest} requires both {.code include_nonce = TRUE} and {.code include_created = TRUE}."
        )
      }

      wsse_ns <- "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-secext-1.0.xsd"
      wsu_ns <- "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd"
      pw_profile_base <- "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-username-token-profile-1.0#"
      nonce_encoding_uri <- paste0(
        "http://docs.oasis-open.org/wss/2004/01/",
        "oasis-200401-wss-soap-message-security-1.0#Base64Binary"
      )

      created_info <- if (is_digest || include_created || include_timestamp) {
        private$resolve_timestamp_value(created, call = environment())
      } else {
        NULL
      }

      security <- xml2::xml_new_root(
        "wsse:Security",
        "xmlns:wsse" = wsse_ns,
        "xmlns:wsu" = wsu_ns
      )

      if (include_timestamp) {
        ts_node <- xml2::xml_add_child(security, "wsu:Timestamp")
        private$populate_timestamp_node(ts_node, ttl = ttl, created_info = created_info, call = environment())
      }

      token <- xml2::xml_add_child(security, "wsse:UsernameToken")
      xml2::xml_add_child(token, "wsse:Username", username)

      raw_nonce <- if (is_digest || include_nonce) {
        private$resolve_nonce_bytes(nonce, call = environment())
      } else {
        NULL
      }

      pw_value <- if (is_digest) {
        digest_input <- c(
          raw_nonce,
          charToRaw(enc2utf8(created_info$text)),
          charToRaw(enc2utf8(password))
        )
        openssl::base64_encode(as.raw(openssl::sha1(digest_input)))
      } else {
        password
      }

      pw_node <- xml2::xml_add_child(token, "wsse:Password", pw_value)
      xml2::xml_set_attr(pw_node, "Type", paste0(pw_profile_base, password_type))

      if (include_nonce) {
        nonce_node <- xml2::xml_add_child(token, "wsse:Nonce", openssl::base64_encode(raw_nonce))
        xml2::xml_set_attr(nonce_node, "EncodingType", nonce_encoding_uri)
      }

      if (include_created) {
        xml2::xml_add_child(token, "wsu:Created", created_info$text)
      }

      security
    },

    #' @description
    #' Generate a WS-Security \code{<wsu:Timestamp>} element
    #' @param ttl Time-to-live in seconds added to \code{created} to compute
    #'   \code{<wsu:Expires>} (default: \code{300}). Ignored when \code{expires}
    #'   is provided explicitly.
    #' @param created Optional UTC creation timestamp as a \code{POSIXt} or
    #'   ISO-8601 character string. Defaults to current UTC time.
    #' @param expires Optional UTC expiration timestamp as a \code{POSIXt} or
    #'   ISO-8601 character string. Defaults to \code{created + ttl}.
    #' @param wrap_security Logical, if \code{TRUE}, wrap \code{<wsu:Timestamp>}
    #'   inside a \code{<wsse:Security>} header element (default: \code{FALSE}).
    #' @return An \code{xml_node} representing \code{<wsu:Timestamp>} (or
    #'   \code{<wsse:Security>} when \code{wrap_security = TRUE}).
    timestamp = function(ttl = 300, created = NULL, expires = NULL, wrap_security = FALSE) {
      if (!is.logical(wrap_security) || length(wrap_security) != 1L || is.na(wrap_security)) {
        soap_abort("{.arg wrap_security} must be {.code TRUE} or {.code FALSE}.")
      }

      wsse_ns <- "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-secext-1.0.xsd"
      wsu_ns <- "http://docs.oasis-open.org/wss/2004/01/oasis-200401-wss-wssecurity-utility-1.0.xsd"

      if (wrap_security) {
        security <- xml2::xml_new_root(
          "wsse:Security",
          "xmlns:wsse" = wsse_ns,
          "xmlns:wsu" = wsu_ns
        )
        ts_node <- xml2::xml_add_child(security, "wsu:Timestamp")
        private$populate_timestamp_node(ts_node, ttl = ttl, created = created, expires = expires, call = environment())
        return(security)
      }

      ts_node <- xml2::xml_new_root("wsu:Timestamp", "xmlns:wsu" = wsu_ns)
      private$populate_timestamp_node(ts_node, ttl = ttl, created = created, expires = expires, call = environment())
      ts_node
    }
  ),
  active = list(),
  private = list(
    resolve_nonce_bytes = function(nonce = NULL, call = parent.frame()) {
      if (is.null(nonce)) {
        return(openssl::rand_bytes(16L))
      }
      if (is.raw(nonce)) {
        if (length(nonce) == 0L) {
          soap_abort("{.arg nonce} raw vector must not be empty.", call = call)
        }
        return(nonce)
      }
      if (is.character(nonce) && length(nonce) == 1L && !is.na(nonce) && nzchar(nonce)) {
        return(charToRaw(enc2utf8(nonce)))
      }
      soap_abort(
        "{.arg nonce} must be {.code NULL}, a non-empty {.cls raw} vector, or a single non-empty string.",
        call = call
      )
    },

    resolve_timestamp_value = function(ts = NULL, call = parent.frame()) {
      if (is.null(ts)) {
        now <- Sys.time()
        return(list(time = now, text = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
      }
      if (inherits(ts, "POSIXt")) {
        if (length(ts) != 1L || is.na(ts)) {
          soap_abort("Timestamp {.cls POSIXt} value must be length 1 and non-NA.", call = call)
        }
        utc_time <- as.POSIXct(ts, tz = "UTC")
        return(list(time = utc_time, text = format(utc_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
      }
      if (is.character(ts) && length(ts) == 1L && !is.na(ts) && nzchar(trimws(ts))) {
        text <- trimws(ts)
        parsed <- soap_parse_xsd_datetime(text)
        return(list(time = parsed, text = text))
      }
      soap_abort(
        "Timestamp must be {.code NULL}, a {.cls POSIXt} object, or a non-empty character string.",
        call = call
      )
    },

    resolve_timestamp_pair = function(
      ttl = 300,
      created = NULL,
      expires = NULL,
      created_info = NULL,
      call = parent.frame()
    ) {
      if (is.null(created_info)) {
        created_info <- private$resolve_timestamp_value(created, call = call)
      }
      if (!is.null(expires)) {
        expires_text <- private$resolve_timestamp_value(expires, call = call)$text
        return(list(created = created_info$text, expires = expires_text))
      }

      if (!is.numeric(ttl) || length(ttl) != 1L || is.na(ttl) || !is.finite(ttl) || ttl < 0) {
        soap_abort("{.arg ttl} must be a single non-negative finite number.", call = call)
      }
      if (is.null(created_info$time) || is.na(created_info$time)) {
        soap_abort(
          "Cannot compute {.field Expires} from unparseable {.arg created} string without explicit {.arg expires}.",
          call = call
        )
      }
      expires_time <- created_info$time + ttl
      list(
        created = created_info$text,
        expires = format(expires_time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      )
    },

    populate_timestamp_node = function(
      ts_node,
      ttl = 300,
      created = NULL,
      expires = NULL,
      created_info = NULL,
      call = parent.frame()
    ) {
      pair <- private$resolve_timestamp_pair(
        ttl = ttl,
        created = created,
        expires = expires,
        created_info = created_info,
        call = call
      )
      xml2::xml_add_child(ts_node, "wsu:Created", pair$created)
      xml2::xml_add_child(ts_node, "wsu:Expires", pair$expires)
      ts_node
    }
  ),
  cloneable = FALSE
)

#' Create a WS-Security UsernameToken Header
#'
#' Stateless functional wrapper around \code{\link{WSSecurity}$username_token()}.
#'
#' @param username The username.
#' @param password The password.
#' @param password_type The password type: \code{"PasswordText"} (default) or
#'   \code{"PasswordDigest"}.
#' @param nonce Optional nonce as a \code{raw} vector or single character string
#'   (UTF-8 encoded). When \code{NULL} (default), 16 cryptographically random
#'   bytes are generated via \code{openssl::rand_bytes()}.
#' @param created Optional UTC creation timestamp as a \code{POSIXt} or
#'   ISO-8601 character string. Defaults to the current UTC time.
#' @param include_nonce Logical, whether to include \code{<wsse:Nonce>}.
#'   Defaults to \code{TRUE} for \code{"PasswordDigest"} and \code{FALSE} for
#'   \code{"PasswordText"}.
#' @param include_created Logical, whether to include \code{<wsu:Created>}
#'   inside \code{<wsse:UsernameToken>}. Defaults to \code{TRUE} for
#'   \code{"PasswordDigest"} and \code{FALSE} for \code{"PasswordText"}.
#' @param include_timestamp Logical, whether to also include a
#'   \code{<wsu:Timestamp>} element in \code{<wsse:Security>} (default: \code{FALSE}).
#' @param ttl Time-to-live in seconds for \code{<wsu:Timestamp>} when
#'   \code{include_timestamp = TRUE} (default: \code{300}).
#' @param dynamic Logical; if \code{TRUE} and neither \code{nonce} nor
#'   \code{created} is supplied, return a zero-argument provider function that
#'   generates a fresh \code{<wsse:Security>} header per request
#'   (default: \code{FALSE}).
#' @return An \code{xml_node} representing the \code{<wsse:Security>} header,
#'   or a provider function when \code{dynamic = TRUE}.
#' @export
wsse_username_token <- function(
  username,
  password,
  password_type = c("PasswordText", "PasswordDigest"),
  nonce = NULL,
  created = NULL,
  include_nonce = NULL,
  include_created = NULL,
  include_timestamp = FALSE,
  ttl = 300,
  dynamic = FALSE
) {
  password_type <- match.arg(password_type)
  if (isTRUE(dynamic) && is.null(nonce) && is.null(created)) {
    force(username)
    force(password)
    force(include_nonce)
    force(include_created)
    force(include_timestamp)
    force(ttl)
    return(function() {
      WSSecurity$new()$username_token(
        username = username,
        password = password,
        password_type = password_type,
        nonce = NULL,
        created = NULL,
        include_nonce = include_nonce,
        include_created = include_created,
        include_timestamp = include_timestamp,
        ttl = ttl
      )
    })
  }
  WSSecurity$new()$username_token(
    username = username,
    password = password,
    password_type = password_type,
    nonce = nonce,
    created = created,
    include_nonce = include_nonce,
    include_created = include_created,
    include_timestamp = include_timestamp,
    ttl = ttl
  )
}

#' Create a Per-Request WS-Security Header Provider
#'
#' Returns a function that generates a fresh \code{<wsse:Security>} header
#' (with a new \code{Nonce}, \code{Created}, and \code{wsu:Timestamp} when
#' enabled) on every SOAP request. Pass the returned provider to
#' \code{client$add_header()}.
#'
#' @inheritParams wsse_username_token
#' @return A zero-argument function returning an \code{xml_node}.
#' @export
wsse_provider <- function(
  username,
  password,
  password_type = c("PasswordText", "PasswordDigest"),
  include_nonce = NULL,
  include_created = NULL,
  include_timestamp = FALSE,
  ttl = 300
) {
  wsse_username_token(
    username = username,
    password = password,
    password_type = password_type,
    include_nonce = include_nonce,
    include_created = include_created,
    include_timestamp = include_timestamp,
    ttl = ttl,
    dynamic = TRUE
  )
}

#' Create a WS-Security Timestamp Element
#'
#' Stateless functional wrapper around \code{\link{WSSecurity}$timestamp()}.
#'
#' @param ttl Time-to-live in seconds added to \code{created} to compute
#'   \code{<wsu:Expires>} (default: \code{300}). Ignored when \code{expires}
#'   is provided explicitly.
#' @param created Optional UTC creation timestamp as a \code{POSIXt} or
#'   ISO-8601 character string. Defaults to current UTC time.
#' @param expires Optional UTC expiration timestamp as a \code{POSIXt} or
#'   ISO-8601 character string. Defaults to \code{created + ttl}.
#' @param wrap_security Logical, if \code{TRUE}, wrap \code{<wsu:Timestamp>}
#'   inside a \code{<wsse:Security>} header element (default: \code{FALSE}).
#' @return An \code{xml_node} representing \code{<wsu:Timestamp>} (or
#'   \code{<wsse:Security>} when \code{wrap_security = TRUE}).
#' @export
wsse_timestamp <- function(
  ttl = 300,
  created = NULL,
  expires = NULL,
  wrap_security = FALSE
) {
  WSSecurity$new()$timestamp(
    ttl = ttl,
    created = created,
    expires = expires,
    wrap_security = wrap_security
  )
}
