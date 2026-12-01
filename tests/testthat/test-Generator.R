test_that("Generator parameterizes author, email, and license_holder with sensible defaults", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  temp_dir <- tempfile("gen_meta")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  gen <- Generator$new(WSDLParser$new(wsdl_path))

  # 1. Default metadata
  gen$generate_package(temp_dir, "DefaultMetaPkg")
  default_desc <- readLines(file.path(temp_dir, "DefaultMetaPkg", "DESCRIPTION"))
  default_lic <- readLines(file.path(temp_dir, "DefaultMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    default_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: DefaultMetaPkg authors", default_lic)))

  # 2. Custom metadata
  gen$generate_package(
    temp_dir,
    "CustomMetaPkg",
    author = "Jane Doe",
    email = "jane.doe@example.com",
    license_holder = "Acme Corp"
  )
  custom_desc <- readLines(file.path(temp_dir, "CustomMetaPkg", "DESCRIPTION"))
  custom_lic <- readLines(file.path(temp_dir, "CustomMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Jane Doe", email = "jane.doe@example.com", role = c\\("aut", "cre"\\)\\)',
    custom_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: Acme Corp", custom_lic)))

  # 3. Fallback handling for NULL, NA, empty, and non-scalar metadata values
  gen$generate_package(
    temp_dir,
    "FallbackMetaPkg",
    author = NA_character_,
    email = "",
    license_holder = NULL
  )
  fallback_desc <- readLines(file.path(temp_dir, "FallbackMetaPkg", "DESCRIPTION"))
  fallback_lic <- readLines(file.path(temp_dir, "FallbackMetaPkg", "LICENSE"))

  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    fallback_desc
  )))
  expect_true(any(grepl("COPYRIGHT HOLDER: FallbackMetaPkg authors", fallback_lic)))

  gen$write_description(
    file.path(temp_dir, "FallbackMetaPkg"),
    "FallbackMetaPkg",
    author = c("A", "B"),
    email = character(0)
  )
  multi_desc <- readLines(file.path(temp_dir, "FallbackMetaPkg", "DESCRIPTION"))
  expect_true(any(grepl(
    'Authors@R: person\\("Package Author", email = "author@example.com", role = c\\("aut", "cre"\\)\\)',
    multi_desc
  )))
})

test_that("Generator unloads temporary roxygenize namespace and supports immediate same-session install", {
  wsdl_path <- test_path("testdata/valid_wsdls/MultiService.xml")
  work_dir <- tempfile("soapr_gen_install_")
  lib_dir <- tempfile("soapr_gen_lib_")
  dir.create(work_dir, recursive = TRUE)
  dir.create(lib_dir, recursive = TRUE)

  pkg_name <- "SameSessionInstallPkg"
  old_lib_paths <- .libPaths()
  old_r_tests <- Sys.getenv("R_TESTS", unset = NA_character_)

  on.exit({
    search_name <- paste0("package:", pkg_name)
    if (search_name %in% search()) {
      tryCatch(detach(search_name, character.only = TRUE, unload = TRUE), error = function(e) NULL)
    }
    if (isNamespaceLoaded(pkg_name)) {
      tryCatch(unloadNamespace(pkg_name), error = function(e) NULL)
    }
    .libPaths(old_lib_paths)
    if (is.na(old_r_tests)) {
      Sys.unsetenv("R_TESTS")
    } else {
      Sys.setenv(R_TESTS = old_r_tests)
    }
    unlink(work_dir, recursive = TRUE)
    unlink(lib_dir, recursive = TRUE)
  }, add = TRUE)

  gen <- Generator$new(WSDLParser$new(wsdl_path))
  gen$generate_package(work_dir, pkg_name)

  expect_false(isNamespaceLoaded(pkg_name))
  expect_false(paste0("package:", pkg_name) %in% search())

  ns_lines <- readLines(file.path(work_dir, pkg_name, "NAMESPACE"))
  expect_true("export(new_client)" %in% ns_lines)
  expect_true("export(Client)" %in% ns_lines)
  expect_true("export(TypeFactory)" %in% ns_lines)
  expect_true("export(get_schema)" %in% ns_lines)
  expect_true("export(soap_nil)" %in% ns_lines)
  expect_true("S3method(print,soap_object)" %in% ns_lines)

  if (!is.na(old_r_tests)) {
    Sys.unsetenv("R_TESTS")
  }
  utils::install.packages(
    file.path(work_dir, pkg_name),
    lib = lib_dir,
    repos = NULL,
    type = "source",
    quiet = TRUE
  )
  .libPaths(c(lib_dir, old_lib_paths))

  exports <- getNamespaceExports(pkg_name)
  expect_true(all(c("new_client", "Client", "TypeFactory", "get_schema", "soap_nil") %in% exports))

  client <- getExportedValue(pkg_name, "new_client")()
  expect_s3_class(client, "Client")

  # Calling write_documentation() while the package is already loaded preserves it;
  # calling when unloaded cleans up after roxygenize()
  expect_true(isNamespaceLoaded(pkg_name))
  gen$write_documentation(file.path(work_dir, pkg_name))
  expect_true(isNamespaceLoaded(pkg_name))

  unloadNamespace(pkg_name)
  expect_false(isNamespaceLoaded(pkg_name))
  gen$write_documentation(file.path(work_dir, pkg_name))
  expect_false(isNamespaceLoaded(pkg_name))
})
