# A null fill_value (typical of coordinate arrays) must read as a plain
# numeric array, not a list-array, in V2 consolidated and V3 stores.

lon <- c(0.05, 0.15, 0.25, 0.35, 0.45)
# the fixture writer needs a dim attribute
as1d <- function(v) array(v, length(v))

test_that("null fill_value reads as numeric via V2 consolidated metadata", {
  root <- file.path(tempdir(), "nullfill-v2c")
  unlink(root, recursive = TRUE)
  suppressWarnings(write_test_zarr(file.path(root, "lon"), as1d(lon), chunk = 5L,
                                   fill = "null", dim_names = "lon"))
  ## .zmetadata is what routes through parse_zmetadata()'s JSON round-trip
  zarray <- readLines(file.path(root, "lon", ".zarray"))
  zattrs <- readLines(file.path(root, "lon", ".zattrs"))
  writeLines(sprintf(paste0(
    '{"zarr_consolidated_format": 1, "metadata": {".zgroup": {"zarr_format": 2}, ',
    '"lon/.zarray": %s, "lon/.zattrs": %s}}'), zarray, zattrs),
    file.path(root, ".zmetadata"))
  unlink(file.path(root, "lon", c(".zarray", ".zattrs")))

  st <- zaro(root, verbose = FALSE)
  m <- zaro_meta(st, "lon", verbose = FALSE)
  expect_identical(m@fill_value, NA_real_)

  for (x in list(zaro_read(st, "lon", verbose = FALSE),
                 zaro_read(st, "lon", meta = zaro_meta(st, verbose = FALSE),
                           verbose = FALSE))) {
    expect_identical(typeof(x), "double")
    expect_identical(as.vector(x), lon)
  }
})

test_that("null fill_value reads as numeric via V3 zarr.json", {
  root <- file.path(tempdir(), "nullfill-v3")
  unlink(root, recursive = TRUE)
  suppressWarnings(write_test_zarr(file.path(root, "lon"), as1d(lon), chunk = 5L,
                                   version = 3L, fill = "null",
                                   dim_names = "lon"))
  st <- zaro(root, verbose = FALSE)
  expect_identical(zaro_meta(st, "lon", verbose = FALSE)@fill_value, NA_real_)
  x <- zaro_read(st, "lon", verbose = FALSE)
  expect_identical(typeof(x), "double")
  expect_identical(as.vector(x), lon)
})

test_that("null fill_value is typed to an integer dtype", {
  root <- file.path(tempdir(), "nullfill-v3-int")
  unlink(root, recursive = TRUE)
  suppressWarnings(write_test_zarr(file.path(root, "k"), as1d(1:5), chunk = 5L,
                                   version = 3L, fill = "null"))
  st <- zaro(root, verbose = FALSE)
  expect_identical(zaro_meta(st, "k", verbose = FALSE)@fill_value, NA_integer_)
  x <- zaro_read(st, "k", verbose = FALSE)
  expect_identical(typeof(x), "integer")
  expect_identical(as.vector(x), 1:5)
})
