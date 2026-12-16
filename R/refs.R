# refs.R -- the refs table: where a key's bytes are, before fetching them
#
# Every store answers store_refs(store, keys) with one row per key:
#
#   key        the Zarr key asked for
#   path       where the bytes are (object URL, file path, or VSI path)
#   offset     byte offset within path (0 for a whole object; negative for
#              the last `size` bytes, as for a shard index at the end)
#   size       bytes to read; NA when the whole object is wanted and its
#              size is not known without a request (native Zarr chunks)
#   transport  how to get them:
#                store   the store's own get (Arrow S3/GCS with its
#                        credentials, or any store without a refs method)
#                http    plain HTTP(S) GET, ranged when length is known
#                s3, gs  an object URL, read with Arrow's default filesystem
#                vsi     a GDAL virtual file path (gdalraster)
#                local   a local file
#                inline  the bytes are in the table (`data` column)
#                absent  no such chunk: reads as fill_value
#   data       list column of raw vectors (NULL unless transport "inline")
#   known      TRUE when the store knows whether the key exists (a
#              reference, manifest or shard index says); FALSE for a native
#              chunk, a whole object that may never have been written (it
#              reads as fill) and is not known to exist until asked for
#
# Column names follow the byterefs view (https://github.com/byterefs/spec):
# path, offset, size, data. zaro_plan() adds present (from transport and
# known: NA for a chunk not known to exist) and dim_0..dim_{n-1}.
#
# Native, virtual and (later) sharded stores all reduce to this, so one
# fetcher and one decoder serve every backend.


#' Build a refs table
#' @noRd
refs_frame <- function(keys, path = NA_character_, offset = NA_real_,
                       size = NA_real_, transport = "store", known = TRUE) {
  n <- length(keys)
  out <- data.frame(key = as.character(keys),
                    path = rep_len(as.character(path), n),
                    offset = rep_len(as.numeric(offset), n),
                    size = rep_len(as.numeric(size), n),
                    transport = rep_len(as.character(transport), n),
                    stringsAsFactors = FALSE)
  out$data <- vector("list", n)
  out$known <- rep_len(as.logical(known), n)
  out
}


#' The transport for a URL or path found in a reference
#' @noRd
url_transport <- function(url) {
  ifelse(grepl("^https?://", url), "http",
  ifelse(grepl("^s3://", url), "s3",
  ifelse(grepl("^gs://", url), "gs",
  ifelse(grepl("^/vsi", url), "vsi", "local"))))
}


#' Reference paths without a protocol, as kerchunk writes s3fs's "bucket/key"
#'
#' Absolute local paths (`/`, `~`, `C:/`, `\\\\server`) are not bare.
#' @noRd
ref_is_bare <- function(path) {
  !is.na(path) & nzchar(path) &
    !grepl("^[A-Za-z][A-Za-z0-9+.-]*://", path) &
    !grepl("^(/|~|\\\\|[A-Za-z]:[/\\\\])", path)
}

#' Give bare reference paths the store's remote protocol
#'
#' fsspec's reference reader takes the protocol for such paths from its
#' `remote_protocol` argument; zaro() takes it from the same argument, or
#' from the reference document when that is in a bucket.
#' @noRd
ref_with_protocol <- function(path, protocol) {
  if (!nzchar(protocol)) return(path)
  bare <- ref_is_bare(path)
  path[bare] <- paste0(protocol, "://", path[bare])
  path
}

#' The remote protocol a reference document implies: that of its bucket
#'
#' Only s3 and gs: a bare path in a document served over HTTP(S) is most
#' likely a bucket and key too, not a host, so it is left to the user.
#' @noRd
ref_doc_protocol <- function(path) {
  if (grepl("^(s3://|/vsis3/)", path)) "s3"
  else if (grepl("^(gs://|/vsigs/)", path)) "gs"
  else ""
}

#' Check zaro(remote_protocol =): NULL, or "s3", "gs", "http", "https", or
#' "" for local files
#' @noRd
check_remote_protocol <- function(x) {
  if (is.null(x)) return(NULL)
  map <- c(s3 = "s3", gs = "gs", gcs = "gs", http = "http", https = "https",
           file = "", local = "")
  p <- if (is.character(x) && length(x) == 1L && !is.na(x)) sub("://$", "", x) else NA
  if (is.na(p) || !(p %in% c(names(map), ""))) {
    stop("'remote_protocol' must be one of \"s3\", \"gs\", \"http\", \"https\" ",
         "or \"\" (local files)", call. = FALSE)
  }
  if (nzchar(p)) unname(map[p]) else ""
}


#' Fetch the bytes for one refs-table row
#'
#' Returns a raw vector, or NULL for an absent chunk (or a whole-object read
#' that finds nothing). A byte range that cannot be read is an error unless
#' `absent_ok`: a reference says the bytes are there, so a missing file is
#' a broken reference, not an unwritten chunk (as for http_fetch()). Shard
#' index reads pass `absent_ok = TRUE`, since a missing shard is unwritten.
#' @noRd
fetch_ref <- function(store, ref, absent_ok = is.na(ref$size)) {
  stopifnot(nrow(ref) == 1L)
  switch(ref$transport,
    absent = NULL,
    inline = ref$data[[1L]],
    store  = if (is.na(ref$size)) store_get(store, ref$key) else
               store_range(store, ref$key, ref$offset, ref$size),
    {
      if (is.na(ref$size)) {
        read_whole(ref$path, ref$transport)
      } else {
        got <- byte_range_read(ref$path, ref$offset, ref$size)
        if (is.null(got) && !absent_ok) stop_missing_ref(ref)
        got
      }
    }
  )
}

#' The error for a reference to a file that is not there
#' @noRd
stop_missing_ref <- function(ref) {
  msg <- sprintf("chunk '%s' refers to '%s', which does not exist", ref$key, ref$path)
  if (ref_is_bare(ref$path)) {
    msg <- paste0(msg, "\nThe path has no protocol, so it was read as a local file. ",
                  "If it is an object in a bucket (bucket/key), give the protocol, ",
                  "e.g. zaro(..., remote_protocol = \"s3\").")
  }
  stop(msg, call. = FALSE)
}

#' Read a reference document with the access given to zaro()
#'
#' s3:// and gs:// objects whose access is known (anonymous, a known public
#' bucket, or S3 keys in the environment) are fetched as HTTPS through the
#' curl pool; anything else through read_whole(). Not found is an error.
#' @noRd
read_object <- function(path, access = list()) {
  if (grepl("^(s3|gs)://", path)) {
    ch <- cloud_https(path, access)
    if (!is.na(ch$url)) {
      got <- http_fetch(ch$url, 0, NA_real_, max_con = 1L,
                        absent_ok = TRUE, opts = ch$opts)[[1L]]
      if (is.null(got)) stop("cannot read '", path, "' (not found, or access denied)",
                             call. = FALSE)
      return(got)
    }
  }
  got <- read_whole(path)
  if (is.null(got)) stop("cannot read '", path, "'", call. = FALSE)
  got
}


#' Read a whole object or file, NULL when it does not exist
#' @noRd
read_whole <- function(url, transport = url_transport(url)) {
  switch(transport,
    http  = vz_http_get(url),
    local = if (file.exists(url)) readBin(url, "raw", file.size(url)) else NULL,
    s3 = , gs = if (!has_arrow()) read_whole(cloud_to_vsi(url), "vsi") else tryCatch({
      fp <- arrow::FileSystem$from_uri(url)
      f <- fp$fs$OpenInputFile(fp$path)
      on.exit(f$close())
      as.raw(f$Read())
    }, error = function(e) NULL),
    vsi = tryCatch({
      vsi <- methods::new(gdalraster::VSIFile, url, "rb")
      tryCatch(vsi$ingest(-1), finally = vsi$close())
    }, error = function(e) NULL),
    stop("unknown transport '", transport, "'", call. = FALSE)
  )
}
