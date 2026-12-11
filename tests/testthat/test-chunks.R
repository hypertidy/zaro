chunk_store <- function(name, skip = list()) {
  x <- array(as.double(seq_len(30)), c(6L, 5L))
  path <- file.path(tempdir(), name)
  write_test_zarr(path, x, chunk = c(2L, 2L), compressor = "none",
                  fill = -1, skip = skip)
  zaro(path, verbose = FALSE)
}

test_that("zaro_chunks matches zaro_chunk for every chunk, missing as NULL", {
  st <- chunk_store("chunks-seq", skip = list(c(1L, 1L)))
  chs <- zaro_chunks(st, "", verbose = FALSE)
  expect_length(chs, 9L)
  expect_null(chs[[5L]])
  for (i in setdiff(seq_along(chs), 5L)) {
    expect_identical(chs[[i]], zaro_chunk(st, "", chs[[i]]$cidx,
                                          verbose = FALSE))
  }
  sub <- zaro_chunks(st, "", ranges = list(NULL, 1L), verbose = FALSE)
  expect_length(sub, 3L)
  expect_identical(sub[[1L]]$cidx, c(0L, 1L))
  expect_null(sub[[2L]])
  expect_identical(sub[[3L]]$cidx, c(2L, 1L))
})

test_that("zaro_chunks decodes on mirai daemons, identical to sequential", {
  skip_if_not_installed("mirai")
  st <- chunk_store("chunks-mirai", skip = list(c(1L, 1L)))
  seq <- zaro_chunks(st, "", verbose = FALSE)

  mirai::daemons(sync = TRUE)
  on.exit(mirai::daemons(0), add = TRUE)
  msgs <- testthat::capture_messages(par <- zaro_chunks(st, "", parallel = TRUE))
  expect_match(msgs, "in parallel via mirai", all = FALSE)
  expect_identical(par, seq)

  f <- function(ch) sum(ch$values)
  expect_identical(
    zaro_chunk_apply(st, "", f, parallel = TRUE, verbose = FALSE),
    zaro_chunk_apply(st, "", f, verbose = FALSE))
})

test_that("parallel falls back to sequential without daemons or few chunks", {
  skip_if_not_installed("mirai")
  st <- chunk_store("chunks-fallback")
  seq <- zaro_chunks(st, "", verbose = FALSE)
  expect_false(mirai::daemons_set())
  msgs <- testthat::capture_messages(par <- zaro_chunks(st, "", parallel = TRUE))
  expect_match(msgs, "running sequentially", all = FALSE)
  expect_identical(par, seq)

  mirai::daemons(sync = TRUE)
  on.exit(mirai::daemons(0), add = TRUE)
  expect_no_message(
    few <- zaro_chunks(st, "", ranges = list(0L, 0:1), parallel = TRUE,
                       verbose = FALSE))
  expect_identical(few, zaro_chunks(st, "", ranges = list(0L, 0:1),
                                    verbose = FALSE))
})

## every non-NULL chunk is the matching region of the assembled read, and
## the sequential and mirai paths agree
expect_chunks_match_read <- function(st, path, n_null) {
  full <- unname(zaro_read(st, path, verbose = FALSE))
  chs <- zaro_chunks(st, path, verbose = FALSE)
  expect_equal(sum(vapply(chs, is.null, logical(1))), n_null)
  for (ch in Filter(Negate(is.null), chs)) {
    idx <- Map(function(s, n) s + seq_len(n), ch$start, ch$shape)
    want <- do.call(`[`, c(list(full), idx, list(drop = FALSE)))
    ## padded edge chunks come back at full chunk size, so crop to `shape`
    got <- do.call(`[`, c(list(ch$values), lapply(ch$shape, seq_len),
                          list(drop = FALSE)))
    expect_equal(as.vector(dim(got)), as.vector(dim(want)))
    expect_equal(as.vector(got), as.vector(want))
  }
  skip_if_not_installed("mirai")
  mirai::daemons(sync = TRUE)
  on.exit(mirai::daemons(0), add = TRUE)
  expect_identical(zaro_chunks(st, path, parallel = TRUE, verbose = FALSE), chs)
}

test_that("zaro_chunks reads a sharded V3 array (inner chunks, pooled)", {
  x <- array(seq_len(9 * 7) / 8, c(9L, 7L))
  path <- file.path(tempdir(), "chunks-shard")
  unlink(path, recursive = TRUE)
  write_sharded_zarr(path, x, shard = c(6L, 4L), inner = c(3L, 2L),
                     empty = list(c(1L, 0L)), missing = list(c(1L, 1L)),
                     dim_names = c("x", "y"))
  st <- zaro(path, verbose = FALSE)
  ## 3 absent inner chunks, as in the zaro_plan() sharding test
  expect_chunks_match_read(st, "", n_null = 3L)
})

make_kerchunk_store <- function() {
  z <- function(v) memCompress(writeBin(as.integer(v), raw(), size = 4L,
                                        endian = "little"), "gzip")
  c00 <- z(c(1, 2, 5, 6)); c01 <- z(c(3, 4, 7, 8)); c02 <- z(c(9, 10, 13, 14))
  src <- tempfile(fileext = ".bin")
  writeBin(c(as.raw(1:7), c00, c01), src)
  refs <- list(
    ".zgroup" = '{"zarr_format": 2}',
    "v/.zarray" = paste0('{"zarr_format": 2, "shape": [2, 8], "chunks": [2, 2], ',
                         '"dtype": "<i4", "compressor": {"id": "zlib", "level": 1}, ',
                         '"fill_value": -1, "filters": null, "order": "C"}'),
    "v/.zattrs" = '{"_ARRAY_DIMENSIONS": ["y", "x"]}',
    "v/0.0" = list(src, 7, length(c00)),
    "v/0.1" = list(src, 7 + length(c00), length(c01)),
    "v/0.2" = paste0("base64:", jsonlite::base64_enc(c02)))
  json <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(version = 1L, refs = refs), auto_unbox = TRUE),
             json)
  zaro(paste0("reference+json://", json), verbose = FALSE)
}

test_that("zaro_chunks reads a kerchunk store: byte ranges, inline, absent", {
  st <- make_kerchunk_store()
  chs <- zaro_chunks(st, "v", verbose = FALSE)
  expect_length(chs, 4L)
  expect_null(chs[[4L]])
  expect_chunks_match_read(st, "v", n_null = 1L)
})

test_that("zaro_chunks reads a VirtualiZarr store: byte ranges and inline", {
  dir <- file.path(tempdir(), "chunks-vz.parq")
  unlink(dir, recursive = TRUE)
  dir.create(file.path(dir, "a"), recursive = TRUE)
  x <- matrix(as.double(1:24), 4, 6, byrow = TRUE)
  bytes <- lapply(seq_len(4), function(i) {
    cy <- (i - 1L) %/% 2L; cx <- (i - 1L) %% 2L
    writeBin(as.vector(t(x[cy * 2 + 1:2, cx * 3 + 1:3])), raw(), size = 8L,
             endian = "little")
  })
  src <- file.path(dir, "source.bin")
  writeBin(do.call(c, bytes), src)
  path <- rep(normalizePath(src), 4)
  raw_col <- vector("list", 4)
  path[3] <- NA
  raw_col[[3]] <- bytes[[3]]
  shard <- data.frame(path = path, offset = c(0, cumsum(lengths(bytes))[1:3]),
                      size = lengths(bytes))
  shard$raw <- raw_col
  nanoparquet::write_parquet(shard, file.path(dir, "a", "refs.0.parq"))
  writeLines(paste0(
    '{"zarr_consolidated_format": 1, "metadata": {',
    '".zgroup": {"zarr_format": 2}, ".zattrs": {}, ',
    '"a/.zarray": {"zarr_format": 2, "shape": [4, 6], "chunks": [2, 3], ',
    '"dtype": "<f8", "compressor": null, "filters": null, ',
    '"fill_value": null, "order": "C"}, ',
    '"a/.zattrs": {"_ARRAY_DIMENSIONS": ["y", "x"]}}}'),
    file.path(dir, ".zmetadata"))
  st <- zaro(paste0("virtualizarr://", dir), verbose = FALSE)
  expect_chunks_match_read(st, "a", n_null = 0L)
  expect_equal(unname(zaro_read(st, "a", verbose = FALSE)), x,
               ignore_attr = TRUE)
})
