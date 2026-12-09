library(testthat)
library(soapr)

test_that("All testdata WSDLs can be parsed and Service created", {

  wsdl_dir <- test_path("testdata/valid_wsdls")
  wsdl_files <- list.files(
    wsdl_dir,
    pattern = "\\.(xml|wsdl)$",
    full.names = TRUE
  )

  expect_gt(length(wsdl_files), 0)

  unsupported_fixtures <- c(
    "ndfdXMLserver.php.wsdl", "KEGG.wsdl", "KEGG_Aug10_2011.wsdl",
    "MODIS_webservice.wsdl", "NNE.wsdl", "bind.wsdl", "brenda.wsdl",
    "marinespecies.wsdl", "metlin.wsdl", "noaa.wsdl", "aws-ec2.wsdl"
  )
  clean_doc_lit <- c("BDTInteractive.xml", "CountryInfoService.xml", "TempConvert.wsdl")

  for (wsdl_file in wsdl_files) {
    file_name <- basename(wsdl_file)

    if (file_name %in% unsupported_fixtures) {
      expect_warning(
        expect_no_error({
          service <- Service$new(wsdl_file, verbose = FALSE)
        }),
        class = "soapr_unsupported_warning"
      )
      expect_gt(length(service$wsdl$unsupported), 0L)
    } else if (file_name %in% clean_doc_lit) {
      expect_no_warning(
        expect_no_error({
          service <- Service$new(wsdl_file, verbose = FALSE)
        })
      )
      expect_length(service$wsdl$unsupported, 0L)
    } else {
      expect_no_error({
        service <- suppressWarnings(Service$new(wsdl_file, verbose = FALSE))
      })
    }

    # Basic assertions
    expect_true(inherits(service, "Service"))
    expect_true(inherits(service$wsdl, "WSDLParser"))
    expect_true(inherits(service$factory, "Factory"))
    expect_true(inherits(service$client, "Client"))

    # Check if services and ports were found
    services <- service$wsdl$get_services()
    expect_gt(length(services), 0)
  }

})
