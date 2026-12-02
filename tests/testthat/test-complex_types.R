test_that("Complex types are parsed and generated correctly", {
  wsdl_path <- "testdata/valid_wsdls/BDTInteractive.xml"
  service <- Service$new(wsdl_path)

  # Missing required enum attribute should fail
  expect_error(service$factory$create("Portfolio"), class = "soap_type_error")

  # Test Factory creation
  portfolio <- service$factory$create("Portfolio", Type = "HOLDINGS", PortfolioCurrency = "USD")
  expect_s3_class(portfolio, "soap_object")
  expect_equal(attr(portfolio, "soap_type"), "Portfolio")
  expect_true("Pos" %in% names(portfolio))
  expect_equal(portfolio$Type, "HOLDINGS")
  expect_equal(portfolio$PortfolioCurrency, "USD")

  # Test Nested objects
  pos <- service$factory$create("Position")
  pos$Value <- 1000
  mid <- service$factory$create("MID")
  mid$ID <- "AAPL"
  mid$IDType <- "TICKER"

  pos$MID <- list(mid)
  portfolio$Pos <- list(pos)

  # Mock transport
  mock_transport <- function(req) {
    body <- req$body$data
    expect_true(grepl('Type="HOLDINGS"', body))
    expect_true(grepl('PortfolioCurrency="USD"', body))
    # No tns: prefix anymore
    expect_true(
      grepl('<MID [^>]*ID="AAPL" IDType="TICKER"[^>]*/>', body) ||
        grepl('<MID [^>]*ID="AAPL" IDType="TICKER"[^>]* />', body)
    )

    httr2::response(
      status_code = 200L,
      url = req$url,
      headers = list(`Content-Type` = "text/xml; charset=utf-8"),
      body = charToRaw(
        '
                    <soap:Envelope xmlns:soap="http://schemas.xmlsoap.org/soap/envelope/">
                        <soap:Body>
                            <SetAdHocPortfolioResponse xmlns="http://barra.com/cp/bdti">
                                <SetAdHocPortfolioResult>Success</SetAdHocPortfolioResult>
                            </SetAdHocPortfolioResponse>
                        </soap:Body>
                    </soap:Envelope>
                '
      )
    )
  }

  # Inject mock transport
  service$client$transport <- mock_transport

  service$client$SetAdHocPortfolio(Portfolio = portfolio)
})
