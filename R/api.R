# api.R - flat public API for zaro
#
# zaro()          open a store
# zaro_list()     list contents
# zaro_meta()     inspect metadata (auto-detects V2/V3, consolidated)
# zaro_read()     read data from an array


#' Open a Zarr store
#'
#' Connects to a Zarr store at the given path or URI. Dispatches to the
#' appropriate backend based on the URI scheme:
#' \itemize{
#'   \item Local paths: base R (no arrow or GDAL needed)
#'   \item \code{s3://}, \code{gs://}: listed and read through Arrow when
#'     arrow is installed, else through GDAL's \code{/vsis3/} or
#'     \code{/vsigs/} (gdalraster). When access is known (anonymous, or S3
#'     keys in the environment) chunks are fetched as HTTPS through the curl
#'     pool instead, see [zaro_fetch()]
#'   \item \code{http://}, \code{https://}: curl (no GDAL); chunk reads are
#'     batched through one connection pool, see [zaro_fetch()]. An HTTP
#'     store can't be listed, so it needs consolidated metadata (or array
#'     names, see [zaro_dataset()])
#'   \item \code{/vsi...}: any GDAL virtual file system path, through gdalraster
#'     (e.g. \code{/vsicurl/https://...} to keep GDAL's HTTP handling)
#'   \item \code{reference+json://}: Kerchunk JSON reference store (the
#'     document local, or on http(s), s3, gs or a \code{/vsi} path)
#'   \item \code{reference+parquet://}: Kerchunk Parquet references, either
#'     the directory kerchunk and VirtualiZarr write (\code{.zmetadata} and
#'     \code{<array>/refs.N.parq}; only the files a selection needs are
#'     read) or a single table of key, url, offset and length
#'   \item \code{virtualizarr://}: the same directory layout, by its older
#'     name here
#'   \item \code{byterefs://} (or the older \code{mdimrefs://}): a byterefs
#'     SQLite byte-reference table (\url{https://github.com/byterefs/spec}),
#'     \code{byterefs/0.1} or the legacy \code{mdim-refs/0.2}. Source paths
#'     are remapped for the store's \code{meta.default_target}; pass
#'     \code{target = "public"} for another target, or \code{target = ""} for
#'     the verbatim sources
#'   \item \code{flatrefs://}: a byterefs flat refs store, the Parquet export
#'     (a directory, local or remote, with \code{arrays.json} and one
#'     \code{refs_<array>.parquet} per array, as raad.virtualize publishes).
#'     Chunk references are read by row group, only those whose dim
#'     statistics can hold the selection, so a table of tens of millions of
#'     rows is never read whole. \code{target} as for \code{byterefs://}
#'   \item \code{icechunk://}: an Icechunk repository through tabularberg,
#'     e.g. \code{icechunk:///path/to/repo?tag=v1}; the query picks
#'     \code{branch}, \code{tag} or \code{snapshot}. An
#'     \code{icechunk_repo}, \code{icechunk_session} or
#'     \code{icechunk_storage} object works too. See [zaro_icechunk()]
#' }
#'
#' For S3 stores, if Arrow returns a 301 redirect (wrong region), zaro will
#' fall through to gdalraster's \code{/vsis3/} which handles region detection
#' automatically.
#'
#' Known public buckets (e.g. cmip6, aodn-cloud-optimised) are accessed
#' anonymously by default. For other public stores, pass
#' \code{anonymous = TRUE}.
#'
#' Kerchunk references may give their files without a protocol, as
#' \code{bucket/key}: kerchunk writes paths as fsspec gave them, and s3fs
#' and gcsfs leave the protocol off. In Python the reader supplies it
#' (fsspec's \code{remote_protocol}); here \code{remote_protocol = "s3"}
#' (or \code{"gs"}, \code{"https"}) does the same. When the reference
#' document is itself in a bucket (\code{s3://} or \code{gs://}), its
#' protocol is the default. Paths with a protocol and absolute local paths
#' are left alone; a byte range in a file that does not exist is an error.
#' The access given to \code{zaro()} (\code{anonymous}, \code{region},
#' \code{endpoint_override}) applies to the referenced files too.
#'
#' Opening reads nothing from the store by default (`source` is only checked
#' to be a non-empty character string); set `validate = TRUE` to read the
#' root metadata at open.
#' @param source character. Path, URI, or reference store locator; or an
#'   Icechunk repository, session or storage from tabularberg (see
#'   [zaro_icechunk()]).
#' @param verbose logical. Emit progress and diagnostic messages. Default
#'   `getOption("zaro.verbose", TRUE)`; set `options(zaro.verbose = FALSE)` to
#'   silence zaro everywhere.
#' @param ... store options: for \code{s3://} and \code{gs://}, arguments for
#'   the Arrow filesystem constructors (e.g. \code{anonymous = TRUE},
#'   \code{region}, \code{endpoint_override}), also used for curl-pool
#'   access; for Kerchunk references (\code{reference+json://},
#'   \code{reference+parquet://}, \code{virtualizarr://}) the same, plus
#'   \code{remote_protocol} (see Details); for \code{byterefs://} and
#'   \code{flatrefs://}, \code{target} (the path remap to apply); for
#'   Icechunk sources, the arguments of
#'   [zaro_icechunk()] (\code{branch}, \code{tag}, \code{snapshot},
#'   \code{authorize}, \code{direct}).
#' @param validate logical. Read the root metadata at open, warning if that
#'   fails. Default `FALSE`.
#' @returns A store object (internal class) for use with other zaro functions.
#'
#' @export
#' @examples
#' ## a small Zarr V3 store shipped with the package
#' f <- system.file("extdata", "example.zarr", package = "zaro")
#' store <- zaro(f)
#' store
#' zaro_list(store)
#' zaro_read(store, "temp", start = c(0, 0, 0), count = c(1, 4, 8))
#'
#' ## other sources (see the "Connecting to stores" article):
#' ## zaro("s3://bucket/store.zarr", anonymous = TRUE)
#' ## zaro("gs://bucket/store.zarr")
#' ## zaro("virtualizarr://https://host/dataset.parq")
#' ## zaro("byterefs:///path/to/store.sqlite")
#' ## zaro("flatrefs://https://host/store", target = "public")
#' @examplesIf interactive() && requireNamespace("blosc", quietly = TRUE)
#' ## a public store over HTTPS (network access; blosc-compressed chunks)
#' aodn <- zaro(paste0("https://aodn-cloud-optimised.s3.ap-southeast-2.amazonaws.com/",
#'                     "model_sea_level_anomaly_gridded_realtime.zarr"))
#' zaro_meta(aodn, "GSLA")
#' zaro_read(aodn, "GSLA", start = c(0, 100, 100), count = c(1, 2, 3))
zaro <- function(source, verbose = zaro_verbose(), ..., validate = FALSE) {
  dots <- list(...)

  # Icechunk: a repository, session or storage from tabularberg, or
  # icechunk://<location>?branch=|tag=|snapshot=
  if (inherits(source, c("icechunk_repo", "icechunk_session", "icechunk_storage"))) {
    return(do.call(zaro_icechunk, c(list(source), dots, list(verbose = verbose))))
  }
  if (is.character(source) && length(source) == 1L && !is.na(source) &&
      grepl("^icechunk://", source)) {
    u <- parse_icechunk_url(source)
    args <- utils::modifyList(u[setdiff(names(u), "location")], dots)
    return(do.call(zaro_icechunk, c(list(u$location), args,
                                    list(verbose = verbose))))
  }

  if (!is.character(source) || length(source) != 1L || is.na(source) || !nzchar(source)) {
    stop("'source' must be a non-empty character string", call. = FALSE)
  }
  # strip trailing slashes - avoids double-slash in file.path() paths
  source <- sub("/+$", "", source)

  # kerchunk references: where the document is, and the access asked for,
  # which its chunks are read with too (known public buckets among those
  # are found per bucket when they are fetched)
  ref_scheme <- "^(reference\\+json|reference\\+parquet|virtualizarr)://"
  ref_doc <- if (grepl(ref_scheme, source)) sub(ref_scheme, "", source)
  ref_access <- cloud_access(dots)
  remote_protocol <- check_remote_protocol(dots[["remote_protocol"]])

  # for cloud URIs, auto-detect anonymous access for known public buckets
  bucket <- extract_bucket(ref_doc %||% source)
  if (!is.null(bucket) && is_known_public(bucket) &&
      !("anonymous" %in% names(dots))) {
    vmsg("known public bucket '", bucket, "', using anonymous access",
         verbose = verbose)
    dots$anonymous <- TRUE
  }


  # Kerchunk JSON reference store
  if (grepl("^reference\\+json://", source)) {
    path <- sub("^reference\\+json://", "", source)
    vmsg("opening Kerchunk JSON reference store: ", path, verbose = verbose)
    store <- parse_kerchunk_json(path, access = cloud_access(dots))
  } else if (grepl("^reference\\+parquet://", source)) {
    # Kerchunk Parquet references: a directory (.zmetadata and
    # <array>/refs.N.parq, as kerchunk and VirtualiZarr write) or one table
    path <- sub("/+$", "", sub("^reference\\+parquet://", "", source))
    if (is_refs_parquet_dir(path)) {
      store <- open_virtualizarr(path, verbose = verbose)
    } else {
      vmsg("opening Kerchunk Parquet reference store: ", path, verbose = verbose)
      store <- parse_kerchunk_parquet(path)
    }
  } else if (grepl("^(byterefs|mdimrefs)://", source)) {
    # byterefs byte-reference table (SQLite), served as a Zarr V2 store
    store <- open_mdimrefs(sub("^(byterefs|mdimrefs)://", "", source),
                           target = dots[["target"]], verbose = verbose)
  } else if (grepl("^flatrefs://", source)) {
    # byterefs flat refs store: arrays.json + refs_<array>.parquet, read by
    # row group
    store <- open_flatrefs(sub("^flatrefs://", "", source),
                           target = dots[["target"]], verbose = verbose)
  } else if (grepl("^virtualizarr://", source)) {
    # VirtualiZarr Parquet reference store (directory with manifests)
    base_url <- sub("^virtualizarr://", "", source)
    store <- open_virtualizarr(base_url, verbose = verbose)
  } else if (grepl("^(s3|gs)://", source) && !has_arrow()) {
    # no arrow: GDAL's /vsis3/ or /vsigs/ through gdalraster
    if (!requireNamespace("gdalraster", quietly = TRUE)) {
      stop("s3:// and gs:// stores need 'arrow' or 'gdalraster'",
           call. = FALSE)
    }
    if (isTRUE(dots[["anonymous"]])) {
      opt <- if (grepl("^s3://", source)) "AWS_NO_SIGN_REQUEST" else "GS_NO_SIGN_REQUEST"
      gdalraster::set_config_option(opt, "YES")
    }
    vsi_root <- cloud_to_vsi(source)
    vmsg("arrow not installed, opening gdalraster VSI store: ", vsi_root,
         verbose = verbose)
    store <- VSIStore(root = vsi_root)
  } else if (grepl("^s3://", source)) {
    # S3 - try Arrow first, fall back to gdalraster /vsis3/ on 301
    vmsg("opening S3 store via Arrow: ", source, verbose = verbose)
    store <- tryCatch({
      fs <- do.call(arrow::S3FileSystem$create, dots)
      root <- sub("^s3://", "", source)
      s <- ArrowStore(root = root, fs = fs)
      store_list(s, prefix = "")
      s
    }, error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("301|redirect|PermanentRedirect", msg, ignore.case = TRUE)) {
        vmsg("Arrow S3 returned 301 (region redirect), falling back to gdalraster /vsis3/",
             verbose = verbose)
        if (!requireNamespace("gdalraster", quietly = TRUE)) {
          stop("S3 bucket requires region-aware access. Either:\n",
               "  - specify region= in zaro(\"", source,
               "\", region = \"ap-southeast-2\", anonymous = TRUE)\n",
               "  - install gdalraster for automatic region detection via /vsis3/",
               call. = FALSE)
        }
        if (isTRUE(dots[["anonymous"]])) {
          gdalraster::set_config_option("AWS_NO_SIGN_REQUEST", "YES")
          vmsg("set AWS_NO_SIGN_REQUEST=YES for anonymous access", verbose = verbose)
        }
        s3_path <- sub("^s3://", "", source)
        vsi_root <- paste0("/vsis3/", s3_path)
        vmsg("using gdalraster VSI store: ", vsi_root, verbose = verbose)
        return(VSIStore(root = vsi_root))  # returns as tryCatch result -> store
      }
      if (grepl("403|AccessDenied|Forbidden|credential", msg, ignore.case = TRUE)) {
        vmsg("access denied - try: zaro(\"", source, "\", anonymous = TRUE)",
             verbose = verbose)
      }
      stop(e)
    })

  } else if (grepl("^gs://", source)) {
    # GCS
    vmsg("opening GCS store via Arrow: ", source, verbose = verbose)
    tryCatch({
      fs <- do.call(arrow::GcsFileSystem$create, dots)
      root <- sub("^gs://", "", source)
      store <- ArrowStore(root = root, fs = fs)
    }, error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("OAuth|credential|403|Forbidden|UNAVAILABLE", msg, ignore.case = TRUE) &&
          !isTRUE(dots[["anonymous"]])) {
        vmsg("authentication failed - try: zaro(\"", source,
             "\", anonymous = TRUE)", verbose = verbose)
      }
      stop(e)
    })
  } else if (grepl("^https?://", source)) {
    # HTTP/HTTPS - curl, batched chunk reads, no GDAL
    vmsg("opening HTTP store: ", source, verbose = verbose)
    store <- HttpStore(root = source, cache = new.env(parent = emptyenv()))
  } else if (grepl("^/vsi", source)) {
    # any GDAL virtual file system path, read through gdalraster
    vmsg("opening gdalraster VSI store: ", source, verbose = verbose)
    store <- VSIStore(root = source)
  } else {

   # local filesystem, base R
   vmsg("opening local store: ", source, verbose = verbose)
   store <- LocalStore(root = normalizePath(source, mustWork = FALSE))
  }
  if (grepl("^(s3|gs)://", source)) store@cloud <- cloud_access(dots)
  if (!is.null(ref_doc)) {
    store@cloud <- ref_access
    store@remote_protocol <- remote_protocol %||% ref_doc_protocol(ref_doc)
  }

  # eagerly probe the store if requested
  if (validate) {
    vmsg("validating store...", verbose = verbose)
    tryCatch(
      zaro_meta(store, verbose = verbose),
      error = function(e) warning("store validation failed: ", conditionMessage(e), call. = FALSE)
    )
  }
  store
}


#' List contents of a Zarr store
#'
#' @param store a store object from [zaro()]
#' @param path character. Path prefix within the store (default root).
#' @param ... arguments for methods (specifically 'recursive = FALSE' is
#'   default for local and Arrow stores)
#' @returns character vector of keys (relative paths).
#'
#' @export
#' @examples
#' f <- system.file("extdata", "example.zarr", package = "zaro")
#' store <- zaro(f)
#' zaro_list(store)
#' zaro_list(store, "temp")
zaro_list <- function(store, path = "", ...) {
  store_list(store, prefix = path, ...)
}


#' Get metadata for a Zarr node
#'
#' Reads and parses the metadata for an array or group at the given path.
#' Automatically detects Zarr V2 (\code{.zarray}/\code{.zattrs}/\code{.zmetadata})
#' vs V3 (\code{zarr.json}) format. For cloud stores, consolidated metadata
#' (\code{.zmetadata} for V2, consolidated \code{zarr.json} for V3) is preferred
#' to minimize the number of requests.
#'
#' @param store a store object from [zaro()]
#' @param path character. Path to the array or group within the store.
#'   Use \code{""} or \code{"/"} for the root group.
#' @param consolidated logical. If \code{TRUE}, attempt to read consolidated
#'   metadata first (default).
#' @param verbose logical. Emit diagnostic messages. Default
#'   `getOption("zaro.verbose", TRUE)`.
#' @returns A ZaroMeta object. For root group requests with consolidated
#'   metadata, the individual array metadata are attached as
#'   \code{attr(, "consolidated")}.
#'
#' @export
#' @examples
#' f <- system.file("extdata", "example.zarr", package = "zaro")
#' store <- zaro(f)
#' zaro_meta(store)                  # the root group
#' zaro_meta(store, "temp")          # an array
#' zaro_meta(store, "detail/elev")   # a sharded array in a nested group
zaro_meta <- function(store, path = "", consolidated = TRUE, verbose = zaro_verbose()) {

  # --- consolidated metadata for root group requests ---
  if (consolidated && (path == "" || path == "/")) {
    # try V3 consolidated zarr.json
    raw <- store_get(store, "zarr.json")
    if (!is.null(raw)) {
      vmsg("found zarr.json at root (Zarr V3)", verbose = verbose)
      cm <- parse_consolidated(raw)
      if (!is.null(cm)) {
        vmsg("reading consolidated metadata (", length(cm), " entries)",
             verbose = verbose)
        root_meta <- parse_zarr_json(raw)
        attr(root_meta, "consolidated") <- cm
        return(root_meta)
      }
      return(parse_zarr_json(raw))
    }

    # try V2 consolidated .zmetadata
    raw <- store_get(store, ".zmetadata")
    if (!is.null(raw)) {
      vmsg("found .zmetadata (Zarr V2 consolidated)", verbose = verbose)
      cm <- parse_zmetadata(raw)
      if (!is.null(cm)) {
        vmsg("  ", length(cm), " arrays: ",
             paste(names(cm), collapse = ", "), verbose = verbose)
        # build root group meta from .zgroup/.zattrs in the same document
        jstxt <- sanitize_json(rawToChar(raw))
        doc <- jsonlite::fromJSON(jstxt, simplifyVector = FALSE)
        entries <- doc[["metadata"]]
        zgroup_raw <- if (".zgroup" %in% names(entries)) {
          charToRaw(to_json_exact(entries[[".zgroup"]]))
        } else {
          NULL
        }
        zattrs_raw <- if (".zattrs" %in% names(entries)) {
          charToRaw(to_json_exact(entries[[".zattrs"]]))
        } else {
          NULL
        }
        root_meta <- if (!is.null(zgroup_raw)) {
          parse_zgroup(zgroup_raw, zattrs_raw)
        } else {
          parse_zgroup(charToRaw('{"zarr_format": 2}'), zattrs_raw)
        }
        attr(root_meta, "consolidated") <- cm
        return(root_meta)
      }
    }
  }

  # --- consolidated lookup for specific variable paths ---
  if (consolidated && nzchar(path) && path != "/") {
    # try V2 .zmetadata (one request for all variables)
    zmeta_raw <- store_get(store, ".zmetadata")
    if (!is.null(zmeta_raw)) {
      vmsg("checking .zmetadata for '", path, "'", verbose = verbose)
      cm <- parse_zmetadata(zmeta_raw)
      if (!is.null(cm) && path %in% names(cm)) {
        vmsg("found '", path, "' in consolidated metadata", verbose = verbose)
        meta <- cm[[path]]
        report_meta(meta, verbose)
        return(meta)
      }
    }
  }

  # --- try V3: zarr.json ---
  v3_key <- if (nzchar(path) && path != "/") {
    paste0(path, "/zarr.json")
  } else {
    "zarr.json"
  }
  raw <- store_get(store, v3_key)
  if (!is.null(raw)) {
    vmsg("found ", v3_key, " (Zarr V3)", verbose = verbose)
    meta <- parse_zarr_json(raw)
    report_meta(meta, verbose)
    return(meta)
  }

  # --- fall back to V2: .zarray / .zgroup / .zattrs ---
  vmsg("no zarr.json found, trying V2 metadata (.zarray/.zgroup)",
       verbose = verbose)

  # try .zarray (array node)
  v2_array_key <- if (nzchar(path) && path != "/") {
    paste0(path, "/.zarray")
  } else {
    ".zarray"
  }
  zarray_raw <- store_get(store, v2_array_key)

  if (!is.null(zarray_raw)) {
    vmsg("found ", v2_array_key, " (Zarr V2 array)", verbose = verbose)

    # also try .zattrs
    v2_attrs_key <- if (nzchar(path) && path != "/") {
      paste0(path, "/.zattrs")
    } else {
      ".zattrs"
    }
    zattrs_raw <- store_get(store, v2_attrs_key)
    if (!is.null(zattrs_raw)) {
      vmsg("found ", v2_attrs_key, verbose = verbose)
    }

    meta <- parse_zarray(zarray_raw, zattrs_raw)
    report_meta(meta, verbose)
    return(meta)
  }

  # try .zgroup (group node)
  v2_group_key <- if (nzchar(path) && path != "/") {
    paste0(path, "/.zgroup")
  } else {
    ".zgroup"
  }
  zgroup_raw <- store_get(store, v2_group_key)

  if (!is.null(zgroup_raw)) {
    vmsg("found ", v2_group_key, " (Zarr V2 group)", verbose = verbose)

    v2_attrs_key <- if (nzchar(path) && path != "/") {
      paste0(path, "/.zattrs")
    } else {
      ".zattrs"
    }
    zattrs_raw <- store_get(store, v2_attrs_key)

    return(parse_zgroup(zgroup_raw, zattrs_raw))
  }

  stop("no Zarr metadata found at path '", path,
       "' (tried zarr.json, .zmetadata, .zarray, .zgroup)", call. = FALSE)
}


#' Read data from a Zarr array
#'
#' Reads a hyperslab from a Zarr array, fetching and decoding the necessary
#' chunks and assembling them into an R array. Supports Zarr V2 and V3,
#' including sharded V3 arrays, and every store [zaro()] opens. The chunks
#' are planned with [zaro_plan()] and fetched together with [zaro_fetch()].
#'
#' @param store a store object from [zaro()], or a [zaro_dataset()] (then
#'   `path` is an array's name in the dataset)
#' @param path character. Path to the array within the store.
#' @param start integer vector. 0-based start indices for each dimension.
#'   Defaults to the origin.
#' @param count integer vector. Number of elements to read along each
#'   dimension. Use \code{NA} for any axis to read the full extent from
#'   \code{start}. Defaults to the full extent.
#' @param meta optional pre-fetched ZaroMeta object. If NULL (default),
#'   metadata is read from the store. Can also be the root group metadata
#'   from \code{zaro_meta(store)} - the array will be looked up by path
#'   in the consolidated entries.
#' @param parallel Ignored, kept for backward compatibility. Fetching is one
#'   pooled [zaro_fetch()] (concurrent for HTTP) and decoding is fast next to
#'   moving chunk bytes and decoded arrays between processes, so reads are
#'   always sequential here. Use [zaro_chunks()] for parallel decoding.
#' @param verbose logical. Emit diagnostic messages. Default
#'   `getOption("zaro.verbose", TRUE)`.
#' @param assemble logical. If `TRUE` (the default) return the assembled
#'   array, else the list of decoded chunks.
#' @returns An R array with dimensions matching \code{count}, in Zarr
#'   dimension order and named by the array's dimension names (the
#'   transpose of [zaro_array()] for C-order arrays). String arrays read as
#'   character.
#'
#' @export
#' @examples
#' f <- system.file("extdata", "example.zarr", package = "zaro")
#' store <- zaro(f)
#' ## the first time step, every lat and lon (start is 0-based)
#' x <- zaro_read(store, "temp", start = c(0, 0, 0), count = c(1, NA, NA))
#' dim(x)
#' ## a window of a sharded array
#' zaro_read(store, "detail/elev", start = c(2, 2), count = c(3, 4))
zaro_read <- function(store, path = "", start = NULL, count = NULL, meta = NULL,
                      parallel = FALSE, verbose = zaro_verbose(), assemble = TRUE) {
  if (path == ".") path <- ""
  if (inherits(store, "zaro_dataset")) {
    a <- dataset_array(store, path, meta)
    store <- a$store; path <- a$path; meta <- a$meta
  }
  if (is.null(meta)) {
    meta <- zaro_meta(store, path, consolidated = TRUE, verbose = verbose)
  }
  # if meta is a group with consolidated entries, look up the array by path
  if (meta@node_type == "group") {
    cm <- attr(meta, "consolidated")
    if (!is.null(cm) && path %in% names(cm)) {
      meta <- cm[[path]]
    } else {
      # fetch fresh
      meta <- zaro_meta(store, path, consolidated = TRUE, verbose = verbose)
    }
  }
  if (meta@node_type != "array") {
    stop("path '", path, "' is a group, not an array", call. = FALSE)
  }

  ndim <- length(meta@shape)
  sel <- resolve_selection(meta, start, count)
  start <- sel$start
  count <- sel$count

  # compute which chunks we need
  chunk_ranges <- chunk_coverage(start, count, meta@chunk_shape)
  n_total <- prod(vapply(chunk_ranges, length, integer(1)))
  vmsg("reading ", n_total, " chunk(s) for path '", path, "'",
       " (V", meta@zarr_format, ")", verbose = verbose)

  # fetch and decode each chunk, then copy the relevant portion into the result
  chunk_indices <- chunk_index_iter(chunk_ranges)

  # -- phase 1: plan + fetch (HTTP batched), then decode --
  plan <- zaro_plan(store, path, meta = meta,
                    chunks = do.call(rbind, chunk_indices), verbose = FALSE)
  raws <- zaro_fetch(store, plan, verbose = verbose)
  decode_one_chunk <- function(i) {
    if (is.null(raws[[i]])) return(NULL)
    list(cidx = chunk_indices[[i]], values = decode_planned(raws[[i]], meta, plan[i, ]))
  }

  decoded <- lapply(seq_along(raws), decode_one_chunk)

  if (!assemble) {
    return(decoded)
  }
  out <- assemble_chunks(decoded, meta, start, count)

  # set dim names if available
  if (!is.null(meta@dimension_names)) {
    names(dim(out)) <- meta@dimension_names
  }

  out
}


# -- internal helpers --------------------------------------------------------

#' Report metadata details verbosely
#' @noRd
report_meta <- function(meta, verbose) {
  if (!isTRUE(verbose)) return(invisible(NULL))
  if (meta@node_type != "array") return(invisible(NULL))

  vmsg("  dtype: ", meta@data_type,
       " | shape: [", paste(meta@shape, collapse = ", "), "]",
       " | chunks: [", paste(meta@chunk_shape, collapse = ", "), "]",
       verbose = verbose)
  if (length(meta@codecs) > 0) {
    codec_names <- vapply(meta@codecs, function(c) c$name, character(1))
    vmsg("  codecs: ", paste(codec_names, collapse = " -> "),
         verbose = verbose)
  }
  if (!is.null(meta@dimension_names)) {
    vmsg("  dimensions: ", paste(meta@dimension_names, collapse = ", "),
         verbose = verbose)
  }
  invisible(NULL)
}


#' Fetch a single chunk's raw bytes from the store
#' @noRd
fetch_chunk <- function(store, path, chunk_idx, meta) {
  plan <- zaro_plan(store, path, meta = meta,
                    chunks = matrix(as.integer(chunk_idx), nrow = 1L),
                    verbose = FALSE)
  zaro_fetch(store, plan, verbose = FALSE)[[1L]]
}


#' Compute which chunks a hyperslab intersects
#'
#' @returns list of length ndim, each element an integer vector of
#'   chunk indices (0-based) along that dimension.
#' @noRd
chunk_coverage <- function(start, count, chunk_shape) {
  end <- start + count - 1L
  lapply(seq_along(start), function(d) {
    first_chunk <- start[d] %/% chunk_shape[d]
    last_chunk  <- end[d] %/% chunk_shape[d]
    seq.int(first_chunk, last_chunk)
  })
}


#' Iterate over all chunk indices in the coverage
#'
#' @param ranges list of integer vectors from chunk_coverage()
#' @returns list of integer vectors, each a chunk multi-index
#' @noRd
chunk_index_iter <- function(ranges) {
  grid <- expand.grid(ranges, KEEP.OUT.ATTRS = FALSE)
  lapply(seq_len(nrow(grid)), function(i) as.integer(grid[i, ]))
}


#' Copy decoded chunks into a `count`-shaped array starting at `start`
#'
#' @param decoded list of `list(cidx, values)` (NULL entries are absent
#'   chunks, left as fill_value)
#' @noRd
assemble_chunks <- function(decoded, meta, start, count) {
  ndim <- length(meta@shape)
  out <- array(meta@fill_value, dim = count)
  slab_end <- start + count - 1L
  order <- meta@raw_meta[["order"]] %||% "C"

  for (result in decoded) {
    if (is.null(result)) next

    cidx <- result$cidx
    values <- result$values

    # this chunk covers [chunk_start, chunk_end] in array coordinates
    chunk_start <- cidx * meta@chunk_shape
    chunk_end   <- pmin(chunk_start + meta@chunk_shape, meta@shape) - 1L

    # region of overlap in array coordinates
    ov_start <- pmax(chunk_start, start)
    ov_end   <- pmin(chunk_end, slab_end)

    # positions within the chunk (0-based) and output (1-based)
    in_chunk_start <- ov_start - chunk_start
    in_chunk_count <- ov_end - ov_start + 1L
    in_out_start   <- ov_start - start + 1L

    # reshape decoded values to actual chunk extent (edge chunks may be short)
    actual_chunk_shape <- pmin(meta@chunk_shape, meta@shape - chunk_start)

    # edge chunks may be full-size (padded) or truncated
    if (length(values) == prod(meta@chunk_shape)) {
      reshape_shape <- meta@chunk_shape
    } else {
      reshape_shape <- actual_chunk_shape
    }
    # C-order: last dimension varies fastest in memory; R is column-major
    if (order == "C") {
      dim(values) <- rev(reshape_shape)
      values <- aperm(values)
    } else {
      dim(values) <- reshape_shape
    }

    # only slice the chunk when it is not wholly inside the requested slab
    if (!all(in_chunk_start == 0L & in_chunk_count == reshape_shape)) {
      src_idx <- lapply(seq_len(ndim), function(d) {
        seq.int(in_chunk_start[d] + 1L, length.out = in_chunk_count[d])
      })
      values <- eval(as.call(c(list(as.name("["), quote(values)), src_idx,
                               list(drop = FALSE))))
    }

    # Assign with the `out[...] <- values` form, evaluated in this frame, so
    # `out` is modified in place. do.call(`[<-`, list(out, ...)) holds a second
    # reference and copies the whole output array for every chunk.
    dst_idx <- lapply(seq_len(ndim), function(d) {
      seq.int(in_out_start[d], length.out = in_chunk_count[d])
    })
    eval(call("<-", as.call(c(list(as.name("["), quote(out)), dst_idx)),
              quote(values)))
  }

  out
}
