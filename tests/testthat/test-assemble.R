make_arr <- function(d) array(as.double(seq_len(prod(d))), d)

test_that("zaro_read assembles edge chunks and windows, C order", {
  x <- make_arr(c(7L, 5L, 3L))
  path <- file.path(tempdir(), "asm-c")
  write_test_zarr(path, x, chunk = c(3L, 2L, 2L), compressor = "none")
  st <- zaro(path, verbose = FALSE)

  full <- zaro_read(st, "", verbose = FALSE)
  expect_equal(dim(full), rev(dim(x)))
  expect_equal(unname(aperm(full)), x, ignore_attr = TRUE)

  ## Zarr order is (3, 5, 7): a window across chunk boundaries and edges
  win <- zaro_read(st, "", start = c(1, 1, 2), count = c(2, 3, 5),
                   verbose = FALSE)
  expect_equal(unname(aperm(win)), x[3:7, 2:4, 2:3], ignore_attr = TRUE)

  one <- zaro_read(st, "", start = c(2, 4, 6), count = c(1, 1, 1),
                   verbose = FALSE)
  expect_equal(as.vector(one), x[7, 5, 3])
})

test_that("zaro_read assembles F order and missing chunks", {
  x <- make_arr(c(6L, 5L))
  path <- file.path(tempdir(), "asm-f")
  write_test_zarr(path, x, chunk = c(4L, 3L), order = "F",
                  compressor = "none", fill = -1, skip = list(c(1L, 1L)))
  st <- zaro(path, verbose = FALSE)
  y <- x
  y[5:6, 4:5] <- -1
  expect_equal(unname(zaro_read(st, "", verbose = FALSE)), y,
               ignore_attr = TRUE)
  expect_equal(unname(zaro_read(st, "", start = c(3, 1), count = c(3, 4),
                                verbose = FALSE)),
               y[4:6, 2:5], ignore_attr = TRUE)
})

test_that("parallel is accepted and ignored by zaro_read and zaro_array", {
  x <- make_arr(c(7L, 5L))
  path <- file.path(tempdir(), "asm-par")
  write_test_zarr(path, x, chunk = c(2L, 2L), compressor = "none")
  st <- zaro(path, verbose = FALSE)
  expect_identical(zaro_read(st, "", parallel = TRUE, verbose = FALSE),
                   zaro_read(st, "", verbose = FALSE))
  skip_if_not_installed("altarr")
  a <- zaro_array(st, "", parallel = TRUE, verbose = FALSE)
  expect_equal(a[seq_along(a)], as.vector(x))
})
