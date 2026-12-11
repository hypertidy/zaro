# utils.R - small helpers

#' Null coalescing operator
#' @noRd
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Default for every `verbose` argument: `getOption("zaro.verbose", TRUE)`
#' @noRd
zaro_verbose <- function() isTRUE(getOption("zaro.verbose", TRUE))

#' Is arrow installed? (Suggests: S3/GCS filesystems, lz4/brotli/snappy)
#' @noRd
has_arrow <- function() requireNamespace("arrow", quietly = TRUE)

#' Stop unless arrow is installed
#' @noRd
need_arrow <- function(what) {
  if (!has_arrow()) {
    stop(what, " needs the 'arrow' package: install.packages(\"arrow\")",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' s3://bucket/key or gs://bucket/key as a GDAL /vsis3/ or /vsigs/ path
#' @noRd
cloud_to_vsi <- function(url) {
  sub("^(s3|gs)://", "/vsi\\1/", url)
}

#' Emit a verbose message (suppressed by suppressMessages)
#' @noRd
vmsg <- function(..., verbose = zaro_verbose()) {
  if (isTRUE(verbose)) message("[zaro] ", ...)
}




#' Sanitize Python-flavoured JSON for R's jsonlite
#'
#' Replaces bare NaN, Infinity, -Infinity with quoted strings.
#' @noRd
sanitize_json <- function(txt) {
  txt <- gsub(":[ \t]*NaN\\b", ":\"NaN\"", txt)
  txt <- gsub(":[ \t]*Infinity\\b", ":\"Infinity\"", txt)
  txt <- gsub(":[ \t]*-Infinity\\b", ":\"-Infinity\"", txt)
  txt
}
## the bare NaN thing look out for
# store <- zaro("virtualizarr://https://raw.githubusercontent.com/mdsumner/virtualized/refs/heads/main/remote/ocean_temp_2023.parq")
# [zaro] opening VirtualiZarr Parquet reference store: https://raw.githubusercontent.com/mdsumner/virtualized/refs/heads/main/remote/ocean_temp_2023.parq> meta <- zaro_meta(store)
# [zaro] found .zmetadata (Zarr V2 consolidated)
#
# Error: lexical error: invalid char in json text.           ar":"GREGORIAN","_FillValue":NaN,"_ARRAY_DIMENSIONS":["Time"                      (right here) --
#
#


#' Extract bucket name from a cloud URI
#'
#' @returns bucket name or NULL if not a cloud URI
#' @noRd
extract_bucket <- function(source) {
  if (!grepl("^(s3|gs)://", source)) return(NULL)
  parts <- strsplit(sub("^(s3|gs)://", "", source), "/")[[1]]
  if (length(parts) >= 1) parts[1] else NULL
}


#' Check if a bucket is known to be public (anonymous access)
#' @noRd
is_known_public <- function(bucket) {
  known <- c(
    # GCS
    "cmip6",
    # S3 - AODN
    "aodn-cloud-optimised",
    # S3 - NOAA / NASA
    "mur-sst", "era5-pds", "noaa-goes16", "noaa-goes17",
    "noaa-gfs-bdp-pds", "noaa-ghcn-pds", "noaa-cdr-sea-ice-conc-monthly",
    "noaa-nexrad-level2", "noaa-nos-cora-pds",
    # S3 - Pangeo / Earthmover
    "pangeo-forge"
  )
  tolower(bucket) %in% known
}



#' Re-serialize a parsed JSON value without loss
#'
#' Consolidated metadata is parsed once and each entry re-serialized for
#' the per-node parsers. jsonlite's default (`digits = 4`) truncates
#' numbers, and `digits = NA` keeps only 15 significant digits; 17 is what
#' every double needs to round-trip exactly (e.g. a CF `scale_factor` of
#' 0.007782219909131527). `null = "null"` keeps JSON null as null.
#' @noRd
to_json_exact <- function(x) {
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = I(17))
}


#' lapply() that can run on mirai daemons
#'
#' `FUN` must be self-contained (a package-level function taking everything
#' it needs from `X` and `...`), as its environment is not sent. Runs
#' sequentially unless `parallel`, there are at least 4 items, mirai is
#' installed and `mirai::daemons()` are set.
#' @noRd
zaro_lapply <- function(X, FUN, ..., parallel = FALSE,
                        verbose = zaro_verbose()) {
  if (!isTRUE(parallel) || length(X) < 4L) return(lapply(X, FUN, ...))
  if (!requireNamespace("mirai", quietly = TRUE)) {
    vmsg("parallel = TRUE needs the mirai package; running sequentially",
         verbose = verbose)
    return(lapply(X, FUN, ...))
  }
  if (!mirai::daemons_set()) {
    vmsg("no mirai daemons set (see mirai::daemons()); running sequentially",
         verbose = verbose)
    return(lapply(X, FUN, ...))
  }
  vmsg("decoding ", length(X), " chunk(s) in parallel via mirai",
       verbose = verbose)
  res <- mirai::mirai_map(X, FUN, .args = list(...))[]
  bad <- which(vapply(res, mirai::is_error_value, logical(1)))
  if (length(bad)) {
    stop("parallel task ", bad[1L], " failed: ",
         paste(as.character(res[[bad[1L]]]), collapse = " "), call. = FALSE)
  }
  res
}
