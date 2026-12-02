test_that("WSDLParser parses BDTInteractive.xml correctly", {
  wsdl_path <- test_path("testdata/valid_wsdls/BDTInteractive.xml")
  wsdl <- WSDLParser$new(wsdl_path)

  expect_s3_class(wsdl, "WSDLParser")

  # Test target namespace
  expect_equal(wsdl$get_target_namespace(), "http://barra.com/cp/bdti")

  # Test services
  services <- wsdl$get_services()
  expect_length(services, 1)
  expect_equal(services[[1]]$name, "BDTInteractive")

  # Test ports
  ports <- services[[1]]$ports
  expect_length(ports, 1)
  expect_equal(ports[[1]]$name, "BDTIWebServicePort")
  expect_equal(ports[[1]]$binding, "BDTIWebServiceBinding")
  expect_match(ports[[1]]$location, "^https://")

  # Test operations
  ops <- wsdl$get_operations("BDTIWebServiceBinding")
  expect_gt(length(ops), 0)
  expect_true("Login" %in% names(ops))
  expect_equal(ops[["Login"]]$action, "")
  expect_equal(ops[["Login"]]$input_message, "LoginInputMessage")
  expect_equal(ops[["Login"]]$output_message, "LoginOutputMessage")

  # Test types
  types <- wsdl$get_type_definitions()
  expect_gt(length(types), 0)
  expect_true("Login" %in% names(types))
  expect_true("LoginResponse" %in% names(types))

  # Check Login type structure
  login_type <- types[["Login"]]
  expect_equal(login_type$kind, "complex")
  expect_true("User" %in% names(login_type$elements))
  expect_true("Password" %in% names(login_type$elements))
})

test_that("WSDLParser fetches remote WSDLs with httr2 config, fetcher, and mocked responses", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  wsdl_xml <- paste(readLines(wsdl_path, warn = FALSE), collapse = "\n")
  wsdl_url <- "https://corp.example.com/soap/service?wsdl"

  captured <- list()
  mock_fetcher <- function(req) {
    captured[[length(captured) + 1L]] <<- req
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(enc2utf8(wsdl_xml))
    )
  }

  # 1. Declarative config list (headers, proxy, TLS options, timeout)
  parser_list <- WSDLParser$new(
    wsdl_url,
    config = list(
      headers = list("X-API-Key" = "secret-key"),
      timeout = 15,
      options = list(ssl_verifypeer = 0L),
      proxy = list(url = "http://proxy.internal", port = 8080L)
    ),
    fetcher = mock_fetcher
  )
  expect_s3_class(parser_list, "WSDLParser")
  expect_identical(names(parser_list$get_services()), c("ServiceA", "ServiceB"))
  expect_length(captured, 1L)
  expect_true(inherits(captured[[1]], "httr2_request"))
  expect_identical(captured[[1]]$url, wsdl_url)
  expect_identical(captured[[1]]$headers[["X-API-Key"]], "secret-key")
  expect_identical(captured[[1]]$options$timeout_ms, 15000)
  expect_identical(captured[[1]]$options$ssl_verifypeer, 0L)
  expect_identical(captured[[1]]$options$proxy, "http://proxy.internal")
  expect_identical(captured[[1]]$options$proxyport, 8080L)

  # 2. Request modifier function config
  parser_fn <- WSDLParser$new(
    wsdl_url,
    config = function(req) {
      req |>
        httr2::req_headers("X-Tenant-Id" = "acme") |>
        httr2::req_timeout(25)
    },
    fetcher = mock_fetcher
  )
  expect_length(captured, 2L)
  expect_identical(captured[[2]]$headers[["X-Tenant-Id"]], "acme")
  expect_identical(captured[[2]]$options$timeout_ms, 25000)
  expect_identical(names(parser_fn$get_services()), c("ServiceA", "ServiceB"))

  # 3. Default httr2::req_perform works with httr2::with_mocked_responses()
  httr2::with_mocked_responses(
    function(req) {
      httr2::response(
        status_code = 200L,
        url = req$url,
        headers = list("Content-Type" = "application/xml"),
        body = charToRaw(enc2utf8(wsdl_xml))
      )
    },
    {
      parser_mocked <- WSDLParser$new(wsdl_url)
      expect_identical(names(parser_mocked$get_services()), c("ServiceA", "ServiceB"))
    }
  )
})

test_that("WSDLParser validates arguments and surfaces remote WSDL HTTP/XML errors", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")

  expect_error(
    WSDLParser$new(wsdl_path, config = "invalid"),
    "`config` must be `NULL`, a function, or a list",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, fetcher = "not-a-fn"),
    "`fetcher` must be `NULL` or a function",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, schema_loader = 42),
    "`schema_loader` must be `NULL` or a function",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_dir = ""),
    "`cache_dir` must be `NULL`, `FALSE`, `TRUE`, or a non-empty file path string",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_dir = NA),
    "`cache_dir` must be `NULL`, `FALSE`, `TRUE`, or a non-empty file path string",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_dir = 123),
    "`cache_dir` must be `NULL`, `FALSE`, `TRUE`, or a non-empty file path string",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_ttl = 0),
    "`cache_ttl` must be a single positive number or `Inf`",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_ttl = -5),
    "`cache_ttl` must be a single positive number or `Inf`",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, cache_ttl = NA_real_),
    "`cache_ttl` must be a single positive number or `Inf`",
    class = "soapr_error"
  )
  expect_error(
    WSDLParser$new(wsdl_path, force_refresh = NA),
    "`force_refresh` must be `TRUE` or `FALSE`",
    class = "soapr_error"
  )

  expect_error(
    WSDLParser$new(
      "https://corp.example.com/private.wsdl",
      fetcher = function(req) {
        httr2::response(status_code = 401L, url = req$url, body = charToRaw("Unauthorized"))
      }
    ),
    "401"
  )

  expect_error(
    WSDLParser$new(
      "https://corp.example.com/empty.wsdl",
      fetcher = function(req) {
        httr2::response(status_code = 200L, url = req$url, body = raw(0))
      }
    ),
    "Empty HTTP response body"
  )
})

test_that("WSDLParser optional disk cache avoids redundant remote fetches and recovers corrupt entries", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  wsdl_xml <- paste(readLines(wsdl_path, warn = FALSE), collapse = "\n")
  wsdl_url <- "https://corp.example.com/enterprise/service?wsdl"

  fetch_count <- 0L
  counting_fetcher <- function(req) {
    fetch_count <<- fetch_count + 1L
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(enc2utf8(wsdl_xml))
    )
  }

  # Off by default (cache_dir = NULL): every instantiation fetches
  WSDLParser$new(wsdl_url, fetcher = counting_fetcher)
  WSDLParser$new(wsdl_url, fetcher = counting_fetcher)
  expect_identical(fetch_count, 2L)

  # Enabled (cache_dir set): second instantiation reads from disk without fetching
  cache_dir <- tempfile("soapr_wsdl_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  fetch_count <- 0L

  p1 <- WSDLParser$new(wsdl_url, fetcher = counting_fetcher, cache_dir = cache_dir)
  expect_identical(fetch_count, 1L)
  cache_files <- list.files(cache_dir, pattern = "\\.xml$", full.names = TRUE)
  expect_length(cache_files, 1L)

  p2 <- WSDLParser$new(
    paste0(wsdl_url, "#fragment"),
    fetcher = function(req) stop("fetcher should not be called on cache hit"),
    cache_dir = cache_dir
  )
  expect_identical(names(p2$get_services()), names(p1$get_services()))

  # Corrupt cache file is safely discarded and re-fetched
  writeLines("not valid xml <<<", cache_files[[1]])
  p3 <- WSDLParser$new(wsdl_url, fetcher = counting_fetcher, cache_dir = cache_dir)
  expect_identical(fetch_count, 2L)
  expect_identical(names(p3$get_services()), c("ServiceA", "ServiceB"))
})

test_that("WSDLParser supports cache_dir = TRUE/FALSE, cache_ttl expiration, and force_refresh", {
  base_wsdl <- paste(readLines(test_path("testdata/valid_wsdls/MultiService.xml"), warn = FALSE), collapse = "\n")
  wsdl_v1 <- sub("ServiceA", "ServiceV1", base_wsdl, fixed = TRUE)
  wsdl_v2 <- sub("ServiceA", "ServiceV2", base_wsdl, fixed = TRUE)
  wsdl_v3 <- sub("ServiceA", "ServiceV3", base_wsdl, fixed = TRUE)
  wsdl_url <- "https://corp.example.com/versioned/service?wsdl"

  current_xml <- wsdl_v1
  fetch_count <- 0L
  mock_fetcher <- function(req) {
    fetch_count <<- fetch_count + 1L
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list("Content-Type" = "text/xml; charset=utf-8"),
      body = charToRaw(enc2utf8(current_xml))
    )
  }

  # 1. cache_dir = FALSE disables caching cleanly
  p_false_1 <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = FALSE)
  p_false_2 <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = FALSE)
  expect_null(p_false_1$cache_dir)
  expect_null(p_false_2$cache_dir)
  expect_identical(fetch_count, 2L)

  # 2. cache_dir = TRUE resolves to tools::R_user_dir("soapr", which = "cache")
  old_cache_env <- Sys.getenv("R_USER_CACHE_DIR", unset = NA_character_)
  tmp_user_root <- tempfile("soapr_user_cache_")
  on.exit({
    if (is.na(old_cache_env)) {
      Sys.unsetenv("R_USER_CACHE_DIR")
    } else {
      Sys.setenv(R_USER_CACHE_DIR = old_cache_env)
    }
    unlink(tmp_user_root, recursive = TRUE)
  }, add = TRUE)
  Sys.setenv(R_USER_CACHE_DIR = tmp_user_root)
  expected_user_cache <- tools::R_user_dir("soapr", which = "cache")

  fetch_count <- 0L
  p_true_1 <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = TRUE)
  expect_identical(p_true_1$cache_dir, expected_user_cache)
  expect_identical(fetch_count, 1L)
  expect_length(list.files(expected_user_cache, pattern = "\\.xml$"), 1L)

  p_true_2 <- WSDLParser$new(
    wsdl_url,
    fetcher = function(req) stop("cache_dir = TRUE should hit user cache"),
    cache_dir = TRUE
  )
  expect_identical(names(p_true_2$get_services()), c("ServiceV1", "ServiceB"))

  # 3. cache_ttl expiration triggers re-fetch and overwrites cache file
  cache_dir <- tempfile("soapr_ttl_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  fetch_count <- 0L
  current_xml <- wsdl_v1

  p_ttl_1 <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = cache_dir, cache_ttl = 60)
  expect_identical(names(p_ttl_1$get_services()), c("ServiceV1", "ServiceB"))
  expect_identical(fetch_count, 1L)

  current_xml <- wsdl_v2
  p_ttl_fresh <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = cache_dir, cache_ttl = 60)
  expect_identical(names(p_ttl_fresh$get_services()), c("ServiceV1", "ServiceB"))
  expect_identical(fetch_count, 1L)

  cache_file <- list.files(cache_dir, pattern = "\\.xml$", full.names = TRUE)[[1]]
  Sys.setFileTime(cache_file, Sys.time() - 120)

  p_ttl_expired <- WSDLParser$new(wsdl_url, fetcher = mock_fetcher, cache_dir = cache_dir, cache_ttl = 60)
  expect_identical(names(p_ttl_expired$get_services()), c("ServiceV2", "ServiceB"))
  expect_identical(fetch_count, 2L)

  p_ttl_reused <- WSDLParser$new(
    wsdl_url,
    fetcher = function(req) stop("Refreshed cache should be reused before TTL expires"),
    cache_dir = cache_dir,
    cache_ttl = 60
  )
  expect_identical(names(p_ttl_reused$get_services()), c("ServiceV2", "ServiceB"))

  # 4. force_refresh = TRUE bypasses valid cache and overwrites cached bytes
  current_xml <- wsdl_v3
  p_forced <- WSDLParser$new(
    wsdl_url,
    fetcher = mock_fetcher,
    cache_dir = cache_dir,
    cache_ttl = Inf,
    force_refresh = TRUE
  )
  expect_identical(names(p_forced$get_services()), c("ServiceV3", "ServiceB"))
  expect_identical(fetch_count, 3L)

  p_after_force <- WSDLParser$new(
    wsdl_url,
    fetcher = function(req) stop("Overwritten cache should be served on subsequent parse"),
    cache_dir = cache_dir
  )
  expect_identical(names(p_after_force$get_services()), c("ServiceV3", "ServiceB"))
})
