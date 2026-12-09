test_that("#115, #116, #106: dynamic and generated clients handle non-enum, multiline docs, and collisions", {
  wsdl <- tempfile(fileext = ".wsdl")
  writeLines(make_generator_hardening_wsdl(), wsdl)
  on.exit(unlink(wsdl), add = TRUE)

  wrap_resp <- function(inner) {
    paste0(
      '<soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">',
      "<soap:Body>", inner, "</soap:Body></soap:Envelope>"
    )
  }

  tx <- function(req) {
    body <- as.character(req$body$data)
    resp <- if (grepl("<headers", body, fixed = TRUE)) {
      wrap_resp('<headersResponse xmlns="urn:gen-harden"><ok>true</ok></headersResponse>')
    } else if (grepl("<print", body, fixed = TRUE)) {
      wrap_resp('<printResponse xmlns="urn:gen-harden"><echo>ok</echo></printResponse>')
    } else if (grepl("<config", body, fixed = TRUE)) {
      wrap_resp('<configResponse xmlns="urn:gen-harden"><v>1</v></configResponse>')
    } else {
      wrap_resp('<ClientResponse xmlns="urn:gen-harden"><out>c</out></ClientResponse>')
    }
    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(resp)
    )
  }

  # Dynamic client emits a single warning listing renames and keeps original fields intact
  dyn_warns <- character(0)
  svc <- withCallingHandlers(
    soap_client(wsdl, transport = tx),
    warning = function(w) {
      dyn_warns <<- c(dyn_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(dyn_warns, 1L)
  expect_match(dyn_warns, "headers_op")
  expect_match(dyn_warns, "print_op")
  expect_match(dyn_warns, "config_op")
  expect_true(is.list(svc$client$headers))

  # Dynamic calls work via renamed methods and client$call()
  expect_true(svc$client$headers_op(addr = list(zip = "10001", color = "RED", code = "10002"))$ok)
  expect_identical(svc$client$call("headers", addr = list(zip = "10001", color = "BLUE"))$ok, TRUE)
  expect_identical(svc$client$print_op(args = "a1", private = "p1")$echo, "ok")
  expect_identical(svc$client$config_op(k = "k1")$v, "1")
  print_out <- paste(utils::capture.output(print(svc$client)), collapse = "\n")
  expect_match(print_out, "headers_op")

  # Generated package builds cleanly with roxygen2 and passes parity checks
  pkg_root <- tempfile("soapr_harden_")
  dir.create(pkg_root)
  on.exit(unlink(pkg_root, recursive = TRUE), add = TRUE)
  gen_warns <- character(0)
  withCallingHandlers(
    soap_generate(wsdl, package_name = "HardenPkg", path = pkg_root, quiet = TRUE),
    warning = function(w) {
      gen_warns <<- c(gen_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  pkg_dir <- file.path(pkg_root, "HardenPkg")
  types_code <- paste(readLines(file.path(pkg_dir, "R", "types.R")), collapse = "\n")
  expect_false(grepl("c\\(\\)", types_code))
  expect_match(types_code, "soap_validate_enum\\(color")

  # Verify Rd alias disambiguation in detached_docs.R
  dd_code <- paste(readLines(file.path(pkg_dir, "R", "detached_docs.R")), collapse = "\n")
  expect_match(dd_code, "@name Client_op")

  pkgload::load_all(pkg_dir, quiet = TRUE)
  on.exit(pkgload::unload("HardenPkg"), add = TRUE)

  tf <- HardenPkg::TypeFactory$new()
  addr_obj <- tf$clone_type(code = "10002", zip = "10001", color = "RED")
  expect_s3_class(addr_obj, "soap_object")
  expect_error(tf$clone_type(zip = "10001", color = "GREEN"), class = "soap_type_error")
  zip_val <- tf$ZipCode("10001")
  expect_s3_class(zip_val, "soap_value")

  stat_cli <- HardenPkg::new_client(transport = tx)
  expect_true(stat_cli$headers_op(addr = addr_obj)$ok)
  expect_identical(stat_cli$call("headers", addr = addr_obj)$ok, TRUE)
  expect_identical(stat_cli$print_op(args = "a1", private = "p1")$echo, "ok")
  expect_identical(stat_cli$config_op(k = "k1")$v, "1")
  stat_print_out <- paste(utils::capture.output(print(stat_cli)), collapse = "\n")
  expect_match(stat_print_out, "headers_op")
  expect_identical(svc$client$Client(id = "cid")$out, "c")
  expect_identical(stat_cli$Client(id = "cid")$out, "c")
  expect_identical(svc$client$last_request$body, stat_cli$last_request$body)
})
