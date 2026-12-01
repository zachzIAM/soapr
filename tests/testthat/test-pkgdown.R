test_that("_pkgdown.yml reference index covers all exported NAMESPACE topics", {
  src_root <- test_path("..", "..")
  pkgdown_path <- file.path(src_root, "_pkgdown.yml")
  ns_path <- file.path(src_root, "NAMESPACE")
  skip_if_not(file.exists(pkgdown_path) && file.exists(ns_path), "_pkgdown.yml not present in installed check tree")

  ns_lines <- readLines(ns_path, warn = FALSE)
  export_lines <- grep("^export\\(", ns_lines, value = TRUE)
  exports <- sub("^export\\(([^)]+)\\)$", "\\1", export_lines)

  s3_lines <- grep("^S3method\\(", ns_lines, value = TRUE)
  s3_methods <- vapply(
    s3_lines,
    function(line) {
      parts <- strsplit(sub("^S3method\\(([^)]+)\\)$", "\\1", line), ",", fixed = TRUE)[[1]]
      paste(trimws(parts), collapse = ".")
    },
    character(1),
    USE.NAMES = FALSE
  )

  expected_topics <- c(exports, s3_methods)
  pkgdown_lines <- readLines(pkgdown_path, warn = FALSE)
  indexed_lines <- grep("^\\s*-\\s+", pkgdown_lines, value = TRUE)
  indexed_topics <- trimws(sub("^\\s*-\\s+", "", indexed_lines))

  missing_topics <- setdiff(expected_topics, indexed_topics)
  expect_identical(
    missing_topics,
    character(0),
    info = paste("Missing from _pkgdown.yml reference index:", paste(missing_topics, collapse = ", "))
  )
})
