test_that("rossi_data loads the Rossi recidivism dataset in CSV and SAS formats", {
  # Test CSV format
  df_csv <- rossi_data(format = "csv")
  expect_s3_class(df_csv, "tbl_df")
  expect_equal(nrow(df_csv), 432)
  expect_true(all(c("week", "arrest", "fin", "age", "prio") %in% names(df_csv)))

  # Test SAS format if haven and readr are installed
  if (requireNamespace("haven", quietly = TRUE) && requireNamespace("readr", quietly = TRUE)) {
    df_sas <- rossi_data(format = "sas")
    expect_s3_class(df_sas, "tbl_df")
    expect_equal(nrow(df_sas), 432)
    expect_equal(df_csv$week, as.numeric(df_sas$week))
    expect_equal(df_csv$arrest, as.numeric(df_sas$arrest))
  }
})

# ---- haven_meta (haven >= 2.6.0) ----------------------------------------------

# read_sas_data() drops the `haven_meta` attribute that haven >= 2.6.0 attaches
# to a data frame and its columns, so a write/read round trip compares equal to
# the data that was written. keep_meta = TRUE keeps it.

test_that("drop_haven_meta() removes haven_meta from the frame and every column, and nothing else", {
  d <- tibble::tibble(x = 1:3, y = c("a", "b", "c"))
  attr(d, "haven_meta") <- list(table = "D")
  attr(d$x, "haven_meta") <- list(format = "BEST12.")
  attr(d$x, "label") <- "An x"
  attr(d$y, "format.sas") <- "$CHAR1."
  out <- drop_haven_meta(d)
  expect_null(attr(out, "haven_meta", exact = TRUE))
  expect_null(attr(out$x, "haven_meta", exact = TRUE))
  expect_identical(attr(out$x, "label", exact = TRUE), "An x")
  expect_identical(attr(out$y, "format.sas", exact = TRUE), "$CHAR1.")
  expect_s3_class(out, "tbl_df")
  # a frame with no metadata comes back unchanged
  plain <- tibble::tibble(x = 1:3)
  expect_identical(drop_haven_meta(plain), plain)
})

test_that("an XPT round trip through read_sas_data() carries no haven_meta and keeps the values", {
  skip_if_not_installed("haven")
  p <- file.path(withr::local_tempdir(), "rossi.xpt")
  orig <- rossi_data()
  write_sas_data(orig, p)
  back <- read_sas_data(p)
  expect_null(attr(back, "haven_meta", exact = TRUE))
  for (nm in names(back)) {
    expect_null(attr(back[[nm]], "haven_meta", exact = TRUE), info = nm)
  }
  expect_equal(names(back), names(orig))
  for (nm in names(orig)) {
    expect_equal(as.vector(back[[nm]]), as.vector(orig[[nm]]), ignore_attr = TRUE, info = nm)
  }
})

test_that("read_sas_data(keep_meta = TRUE) keeps haven's metadata", {
  skip_if_not_installed("haven", "2.6.0")
  p <- file.path(withr::local_tempdir(), "rossi.xpt")
  write_sas_data(rossi_data(), p)
  kept <- read_sas_data(p, keep_meta = TRUE)
  expect_false(is.null(attr(kept$week, "haven_meta", exact = TRUE)))
  expect_identical(drop_haven_meta(kept), read_sas_data(p))
})

test_that("read_sas_data() checks keep_meta", {
  p <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1), p, row.names = FALSE)
  expect_error(read_sas_data(p, keep_meta = NA), "`keep_meta` must be TRUE or FALSE")
  expect_error(read_sas_data(p, keep_meta = c(TRUE, FALSE)), "`keep_meta` must be TRUE or FALSE")
})
