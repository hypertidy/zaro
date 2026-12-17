## a kerchunk V1 JSON store over a local "archival" file: two zlib chunks
## at byte offsets, one inline chunk, one base64 inline chunk, one absent
make_kerchunk <- function() {
  z <- function(v) memCompress(writeBin(as.integer(v), raw(), size = 4L,
                                        endian = "little"), "gzip")
  c00 <- z(c(1, 2, 5, 6)); c01 <- z(c(3, 4, 7, 8))
  src <- tempfile(fileext = ".bin")
  writeBin(c(as.raw(1:7), c00, c01), src)
  c02 <- z(c(9, 10, 13, 14))
  zarray <- paste0('{"zarr_format": 2, "shape": [2, 8], "chunks": [2, 2], ',
                   '"dtype": "<i4", "compressor": {"id": "zlib", "level": 1}, ',
                   '"fill_value": -1, "filters": null, "order": "C"}')
  refs <- list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = zarray,
    "v/.zattrs" = '{"_ARRAY_DIMENSIONS": ["y", "x"]}',
    "v/0.0" = list(src, 7, length(c00)),
    "v/0.1" = list(src, 7 + length(c00), length(c01)),
    "v/0.2" = paste0("base64:", jsonlite::base64_enc(c02))
  )
  json <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(version = 1L, refs = refs), auto_unbox = TRUE),
             json)
  list(json = json, src = src, sizes = c(length(c00), length(c01)))
}

test_that("zaro_plan() on a kerchunk store gives byte ranges, inline, absent", {
  k <- make_kerchunk()
  store <- zaro(paste0("reference+json://", k$json), verbose = FALSE)
  p <- zaro_plan(store, "v", verbose = FALSE)
  expect_s3_class(p, "zaro_plan")
  expect_equal(p$key, c("v/0.0", "v/0.1", "v/0.2", "v/0.3"))
  expect_equal(p$transport, c("local", "local", "inline", "absent"))
  expect_equal(p$offset[1:2], c(7, 7 + k$sizes[1]))
  expect_equal(p$size[1:2], k$sizes)
  expect_equal(p$path[1], k$src)
  expect_equal(c(p$dim_0[3], p$dim_1[3]), c(0L, 2L))
  ## byterefs view columns first, then zaro's own
  expect_equal(names(p), c("dim_0", "dim_1", "present", "path", "offset", "size",
                           "data", "key", "transport"))
  expect_equal(p$present, c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(attr(p, "array"), "v")

  ## every row fetches the same bytes store_get() gives
  for (i in seq_len(nrow(p))) {
    expect_identical(zaro:::fetch_ref(store, p[i, ]), store_get(store, p$key[i]))
  }
  ## and the data read through the same path (base64 inline decoded)
  expect_equal(zaro_read(store, "v", verbose = FALSE),
               array(c(1, 5, 2, 6, 3, 7, 4, 8, 9, 13, 10, 14, -1, -1, -1, -1),
                     c(2, 8)), ignore_attr = TRUE)

  s <- zaro:::plan_summary(p)
  expect_equal(s$requests, 2L)
  expect_equal(s$bytes, sum(k$sizes))
  expect_output(print(p), "4 chunk\\(s\\), 2 request\\(s\\)")
})

test_that("zaro_plan() selections and explicit chunk indices", {
  k <- make_kerchunk()
  store <- zaro(paste0("reference+json://", k$json), verbose = FALSE)
  p <- zaro_plan(store, "v", start = c(0, 3), count = c(1, 2), verbose = FALSE)
  expect_equal(p$key, c("v/0.1", "v/0.2"))
  p2 <- zaro_plan(store, "v", chunks = rbind(c(0, 3), c(0, 0)), verbose = FALSE)
  expect_equal(p2$key, c("v/0.3", "v/0.0"))
  expect_error(zaro_plan(store, "v", chunks = rbind(c(0, 4)), verbose = FALSE),
               "outside the chunk grid")
})

test_that("zaro_plan() on a native local store: whole objects, no request", {
  x <- array(seq_len(20) / 2, c(5L, 4L))
  path <- file.path(tempdir(), "plan-native")
  unlink(path, recursive = TRUE)
  write_test_zarr(path, x, chunk = c(2L, 3L), skip = list(c(1L, 1L)))
  store <- zaro(path, verbose = FALSE)
  p <- zaro_plan(store, verbose = FALSE)
  expect_equal(nrow(p), 6L)
  expect_true(all(p$transport == "local"))
  expect_true(all(is.na(p$size)))
  ## under the store's root, which is normalized (macOS /var is /private/var,
  ## Windows short names are expanded), so not always the path given
  expect_equal(p$path, file.path(store@root, p$key))
  ## the skipped chunk is planned: no chunk is known to exist until asked
  ## for (#34), and it fetches as NULL, like store_get()
  expect_true(all(is.na(p$present)))
  for (i in seq_len(nrow(p))) {
    expect_identical(zaro:::fetch_ref(store, p[i, ]), store_get(store, p$key[i]))
  }
  expect_output(print(p), "6 whole object")
  expect_output(print(p), "unchecked: 6 chunk")

  ## check = TRUE asks: the skipped chunk is absent, the rest present
  pc <- zaro_plan(store, check = TRUE, verbose = FALSE)
  gone <- pc$dim_0 == 1L & pc$dim_1 == 1L
  expect_equal(pc$present, !gone)
  expect_equal(pc$transport[gone], "absent")
  expect_true(is.na(pc$path[gone]))
  expect_equal(pc[!gone, c("path", "offset", "size")],
               p[!gone, c("path", "offset", "size")])
  expect_equal(zaro:::plan_summary(pc)$requests, 5L)
  expect_no_match(paste(capture.output(print(pc)), collapse = "\n"), "unchecked")
  expect_equal(zaro_fetch(store, pc, verbose = FALSE),
               zaro_fetch(store, p, verbose = FALSE), ignore_attr = "stats")
})

test_that("a reference store knows which chunks exist", {
  ## present or absent, never unchecked, check or not
  k <- make_kerchunk()
  store <- zaro(paste0("reference+json://", k$json), verbose = FALSE)
  p <- zaro_plan(store, "v", verbose = FALSE)
  expect_equal(p$present, c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(zaro_plan(store, "v", check = TRUE, verbose = FALSE), p)
})

test_that("check = TRUE over HTTP: HEAD requests, NA where HEAD is refused", {
  root <- tempfile("plan-http")
  dir.create(root)
  x <- array(seq_len(20) / 2, c(5L, 4L))
  for (a in c("a.zarr", "nohead.zarr")) {
    write_test_zarr(file.path(root, a), x, chunk = c(2L, 3L), skip = list(c(1L, 1L)))
  }
  srv <- local_range_server(root)
  on.exit(srv$stop(), add = TRUE)

  store <- zaro(paste0(srv$url, "/a.zarr"), verbose = FALSE)
  m <- zaro_meta(store, verbose = FALSE)
  n0 <- srv$stats()$requests
  p <- zaro_plan(store, meta = m, verbose = FALSE)
  n1 <- srv$stats()$requests
  expect_equal(n1 - n0, 0L)                            # no request
  expect_true(all(is.na(p$present)))
  pc <- zaro_plan(store, meta = m, check = TRUE, verbose = FALSE)
  expect_equal(srv$stats()$requests - n1, 6L)          # a HEAD per chunk
  gone <- pc$dim_0 == 1L & pc$dim_1 == 1L
  expect_equal(pc$present, !gone)
  expect_equal(pc$transport, ifelse(gone, "absent", "http"))
  got <- zaro_fetch(store, pc, verbose = FALSE)
  expect_equal(attr(got, "stats")$requests, 5L)
  expect_null(got[[which(gone)]])

  ## a server that refuses HEAD leaves them unchecked
  s2 <- zaro(paste0(srv$url, "/nohead.zarr"), verbose = FALSE)
  expect_true(all(is.na(zaro_plan(s2, check = TRUE, verbose = FALSE)$present)))
})

test_that("check = TRUE on an Arrow store lists each chunk directory", {
  skip_if_not_installed("arrow")
  x <- array(seq_len(20) / 2, c(5L, 4L))
  path <- file.path(tempdir(), "plan-arrow")
  unlink(path, recursive = TRUE)
  write_test_zarr(path, x, chunk = c(2L, 3L), skip = list(c(1L, 1L)))
  root <- normalizePath(path, winslash = "/")
  store <- zaro:::ArrowStore(root = root, fs = arrow::LocalFileSystem$create())
  keys <- c("0.0", "1.1", "1.2", "9.9")
  expect_equal(zaro:::store_has(store, keys), c(TRUE, FALSE, TRUE, FALSE))
  ## a directory that is not there holds none of them
  expect_equal(zaro:::store_has(store, c("nope/0.0", "0.1")), c(FALSE, TRUE))
})

test_that("zaro_plan() accepts a zaro_dataset", {
  x <- array(1:6, c(3L, 2L))
  path <- file.path(tempdir(), "plan-ds")
  unlink(path, recursive = TRUE)
  dir.create(path)
  writeLines('{"zarr_format": 2}', file.path(path, ".zgroup"))
  write_test_zarr(file.path(path, "a"), x, chunk = c(3L, 2L), dim_names = c("x", "y"))
  ds <- zaro_dataset(path, verbose = FALSE)
  expect_equal(zaro_plan(ds, "a", verbose = FALSE)$key, "a/0.0")
})

test_that("a selection past the array's extent is clamped, with a warning", {
  store <- zaro(system.file("extdata", "example.zarr", package = "zaro"),
                verbose = FALSE)
  expect_warning(
    x <- zaro_read(store, "temp", start = c(2, 6, 10), count = c(5, 4, 10),
                   verbose = FALSE),
    "exceeds array extent on dimension\\(s\\) 1, 2, 3; clamping")
  expect_equal(dim(x), c(time = 1L, lat = 2L, lon = 6L))
  expect_warning(p <- zaro_plan(store, "temp", start = c(0, 0, 15),
                                count = c(1, 1, 5), verbose = FALSE),
                 "dimension\\(s\\) 3; clamping")
  expect_equal(nrow(p), 1L)
})

test_that("rows of a plan are a plan; a selection of its columns is a data frame", {
  s <- zaro(system.file("extdata", "example.zarr", package = "zaro"), verbose = FALSE)
  p <- zaro_plan(s, "temp", verbose = FALSE)

  rows <- p[1:2, ]
  expect_s3_class(rows, "zaro_plan")
  expect_identical(attr(rows, "array"), "temp")
  expect_output(print(rows), "<zaro_plan> 'temp': 2 chunk")

  ## printing these failed ("undefined columns selected")
  for (sub in list(p[c("key", "path")], p[, c("key", "path")],
                   p[1:2, c("key", "transport")])) {
    expect_identical(class(sub), "data.frame")
    expect_null(attr(sub, "array"))
    expect_output(print(sub), "key")
  }
  expect_type(p[, "path"], "character")
})
