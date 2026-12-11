## kerchunk references whose paths have no protocol, "bucket/key" as s3fs
## gives them (#43, NOAA CORA)

write_kerchunk <- function(refs, dir = tempfile("kerchunk")) {
  dir.create(dir, showWarnings = FALSE)
  json <- file.path(dir, "refs.json")
  writeLines(jsonlite::toJSON(list(version = 1L, refs = refs), auto_unbox = TRUE), json)
  json
}

zarray_i4 <- function(shape, chunks) {
  sprintf(paste0('{"zarr_format": 2, "shape": [%s], "chunks": [%s], "dtype": "<i4", ',
                 '"compressor": null, "fill_value": 0, "filters": null, "order": "C"}'),
          paste(shape, collapse = ", "), paste(chunks, collapse = ", "))
}

test_that("bare reference paths take remote_protocol; others are left alone", {
  json <- write_kerchunk(list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray_i4(c(2, 8), c(2, 2)),
    "v/0.0" = list("bucket/dir/a.nc", 0, 16),
    "v/0.1" = list("s3://other/b.nc", 0, 16),
    "v/0.2" = list("/abs/c.nc", 0, 16),
    "v/0.3" = list("https://host/d.nc", 0, 16)))
  keys <- sprintf("v/0.%d", 0:3)
  plan_of <- function(...) {
    s <- zaro(paste0("reference+json://", json), ..., verbose = FALSE)
    p <- zaro_plan(s, "v", verbose = FALSE)
    p[match(keys, p$key), ]
  }

  p <- plan_of(remote_protocol = "s3")
  expect_equal(p$path, c("s3://bucket/dir/a.nc", "s3://other/b.nc", "/abs/c.nc",
                         "https://host/d.nc"))
  expect_equal(p$transport, c("s3", "s3", "local", "http"))

  ## fsspec's "gcs" is gs, and "s3://" is accepted for "s3"
  expect_equal(plan_of(remote_protocol = "gcs")$path[1], "gs://bucket/dir/a.nc")
  expect_equal(plan_of(remote_protocol = "s3://")$path[1], "s3://bucket/dir/a.nc")

  ## without it (a local document), bare paths are local files, as before
  p0 <- plan_of()
  expect_equal(p0$path[1], "bucket/dir/a.nc")
  expect_equal(p0$transport[1], "local")
  expect_equal(plan_of(remote_protocol = "")$transport[1], "local")

  expect_error(plan_of(remote_protocol = "ftp"), "remote_protocol")
})

test_that("a reference document in a bucket gives bare paths its protocol", {
  expect_equal(ref_doc_protocol("s3://b/refs.json"), "s3")
  expect_equal(ref_doc_protocol("/vsis3/b/refs.json"), "s3")
  expect_equal(ref_doc_protocol("gs://b/refs.json"), "gs")
  expect_equal(ref_doc_protocol("/vsigs/b/refs.json"), "gs")
  ## over HTTP(S) a bare path is most likely bucket/key too, not a host
  expect_equal(ref_doc_protocol("https://b.s3.amazonaws.com/refs.json"), "")
  expect_equal(ref_doc_protocol("/tmp/refs.json"), "")

  expect_equal(ref_is_bare(c("b/k", "s3://b/k", "/abs", "~/x", "C:/x", "\\\\srv\\x", "", NA)),
               c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE))
})

test_that("a reference to a file that is not there is an error, not fill", {
  ## a bare path read as a local file: the error says to give the protocol
  bare <- write_kerchunk(list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray_i4(c(2, 2), c(2, 2)),
    "v/0.0" = list("noaa-bucket/data/a.nc", 0, 16)))
  s <- zaro(paste0("reference+json://", bare), verbose = FALSE)
  expect_error(zaro_read(s, "v", verbose = FALSE),
               "does not exist.*remote_protocol = \"s3\"")
  expect_error(zaro_fetch(s, zaro_plan(s, "v", verbose = FALSE), verbose = FALSE),
               "does not exist")

  ## an absolute path that is missing: the same error, without the hint
  gone <- normalizePath(file.path(tempdir(), "no-such-source.nc"), mustWork = FALSE)
  abs <- write_kerchunk(list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray_i4(c(2, 2), c(2, 2)),
    "v/0.0" = list(gone, 0, 16)))
  s2 <- zaro(paste0("reference+json://", abs), verbose = FALSE)
  err <- tryCatch(zaro_read(s2, "v", verbose = FALSE), error = conditionMessage)
  expect_match(err, "does not exist", fixed = TRUE)
  expect_no_match(err, "remote_protocol", fixed = TRUE)

  ## a chunk with no reference still reads as fill
  none <- write_kerchunk(list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray_i4(c(2, 2), c(2, 2))))
  s3 <- zaro(paste0("reference+json://", none), verbose = FALSE)
  expect_equal(as.vector(zaro_read(s3, "v", verbose = FALSE)), rep(0L, 4))
})

test_that("bare paths with remote_protocol = \"http\", the document over HTTP", {
  root <- tempfile("bare-http")
  dir.create(root)
  writeBin(1:8, file.path(root, "src.bin"), size = 4L, endian = "little")
  srv <- local_range_server(root)
  on.exit(srv$stop(), add = TRUE)
  host <- sub("^http://", "", srv$url)                 # "127.0.0.1:port"
  writeLines(jsonlite::toJSON(list(version = 1L, refs = list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray_i4(8, 4),
    "v/0" = list(paste0(host, "/src.bin"), 0, 16),
    "v/1" = list(paste0(host, "/src.bin"), 16, 16))), auto_unbox = TRUE),
    file.path(root, "refs.json"))

  s <- zaro(paste0("reference+json://", srv$url, "/refs.json"),
            remote_protocol = "http", verbose = FALSE)
  expect_equal(zaro_plan(s, "v", verbose = FALSE)$transport, c("http", "http"))
  expect_equal(as.vector(zaro_read(s, "v", verbose = FALSE)), 1:8)

  ## a reference document that is not there is an error at open
  expect_error(zaro(paste0("reference+json://", srv$url, "/nope.json"), verbose = FALSE),
               "cannot read")
})
