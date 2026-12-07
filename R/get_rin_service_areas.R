#' @importFrom dbplyr remote_con
NULL

# Internal: SQL clause that makes a vintage's two flags logical, "" when they
# already are.
#
# `latest_version` and `primary_county_flag` are logical from the 2026-10-13
# build onward. Vintages published before that (through 20261012) store them as
# "Yes"/"No" strings, and a published vintage is never rewritten, so those are
# converted here to give every vintage the same types. Keyed to the column
# type, so a logical vintage is read untouched and its filters still push down
# into the parquet scan.
.rin_legacy_flag_sql <- function(con, uri) {
  flags  <- c("primary_county_flag", "latest_version")
  probe  <- DBI::dbGetQuery(con, sprintf(
    "SELECT %s FROM read_parquet('%s') LIMIT 0", paste(flags, collapse = ", "), uri
  ))
  legacy <- flags[vapply(probe[flags], is.character, logical(1))]

  if (length(legacy) == 0) return("")
  sprintf(" REPLACE (%s)",
          paste(sprintf("(%s = 'Yes') AS %s", legacy, legacy), collapse = ", "))
}

# dplyr::tbl() on a DBI connection dispatches to dbplyr, which dplyr only
# Suggests, so rin_service_areas_tbl() fails without it. No code here calls
# dbplyr directly (remote_con is what the docs tell callers to use), so the
# importFrom above is what records the hard dependency for R CMD check.

# Internal: DuckDB connection for reading this package's S3 parquet.
#
# `require_local = TRUE`: cori.data.rin is a private bucket and is not on the
# credential-vending endpoint's allowlist, so only valid IAM credentials
# configured locally can read it. Asking for local credentials up front turns
# what would be an opaque S3 access-denied error mid-query into a clear
# message.
.rin_s3_con <- function(s3_bucket) {
  con <- cori.data.s3::connect_to_s3(s3_bucket, require_local = TRUE)
  DBI::dbExecute(con, sprintf("SET temp_directory = '%s';", tempdir()))
  con
}


# Internal: normalize a vintage argument to a `vintage_YYYYMMDD` tag.
.rin_resolve_vintage <- function(vintage, s3_bucket, s3_path_prefix, con) {
  if (identical(vintage, "latest")) {
    latest_rin_vintage(s3_bucket, s3_path_prefix, con = con)
  } else if (startsWith(vintage, "vintage_")) {
    vintage
  } else {
    sprintf("vintage_%s", vintage)
  }
}


# Internal: read the parquet as plain parquet, `geometry` as WKB bytes.
#
# With GeoParquet conversion on (DuckDB's default), DuckDB reads `geometry`
# according to the file's "geo" metadata, and neither generation of the file
# survives that from R:
#   - vintages through 20261030 were written by sfarrow, whose "geo" metadata
#     has no `version` key, and DuckDB refuses the file outright
#     ("Geoparquet metadata does not have a version");
#   - vintages from 20261127 are written by GDAL as valid GeoParquet 1.1, and
#     DuckDB 1.5 converts `geometry` to its GEOMETRY type, which the R duckdb
#     client cannot return ("Unknown column type for prepare: GEOMETRY(...)").
# With conversion off, both read the same way: `geometry` arrives as a BLOB of
# WKB, which .rin_as_sf() turns into sf when geometry is wanted.
#
# Set on the connection before any query or dplyr::tbl() touches the file,
# since tbl() reads the schema as soon as it is built.
.rin_plain_parquet <- function(con) {
  DBI::dbExecute(con, "SET enable_geoparquet_conversion = false;")
  invisible(con)
}


# Internal: the CRS a vintage's "geo" metadata declares for `geometry`.
#
# GDAL writes PROJJSON (GeoParquet 1.x); sfarrow wrote WKT. With no CRS stated,
# GeoParquet defines the default as OGC:CRS84. Read with conversion off, since
# conversion on refuses the sfarrow files before the metadata can be read.
.rin_parquet_crs <- function(con, uri) {
  geo <- DBI::dbGetQuery(con, sprintf(
    "SELECT decode(value) AS geo FROM parquet_kv_metadata('%s') WHERE decode(key) = 'geo'",
    uri
  ))$geo
  if (length(geo) == 0) {
    stop("No GeoParquet 'geo' metadata in ", uri, call. = FALSE)
  }

  crs <- jsonlite::fromJSON(geo[1], simplifyVector = FALSE)$columns$geometry$crs
  if (is.null(crs)) return(sf::st_crs("OGC:CRS84"))
  if (is.character(crs)) return(sf::st_crs(crs))
  sf::st_crs(as.character(jsonlite::toJSON(crs, auto_unbox = TRUE, digits = NA)))
}


# Internal: turn a data.frame whose `geometry` is WKB bytes into an sf object.
.rin_as_sf <- function(df, crs) {
  wkb <- structure(unclass(df$geometry), class = "WKB")
  df$geometry <- NULL
  sf::st_sf(df, geometry = sf::st_as_sfc(wkb, crs = crs))
}


# Internal: SELECT over one vintage's parquet, flags made logical, with or
# without `geometry`.
.rin_service_areas_sql <- function(con, uri, geom = FALSE) {
  sprintf("SELECT *%s%s FROM read_parquet('%s')",
          if (geom) "" else " EXCLUDE (geometry)",
          .rin_legacy_flag_sql(con, uri), uri)
}


#' Return the current latest vintage of rin_service_areas on S3
#'
#' Reads the `_LATEST` pointer written by `write_rin_service_areas_to_s3()`.
#' Requires locally configured IAM credentials -- see
#' [get_rin_service_areas()].
#'
#' @param s3_bucket Character. S3 bucket. Default: `"cori.data.rin"`.
#' @param s3_path_prefix Character. Optional prefix, e.g. `"test/"`. Must match
#'   the prefix `_LATEST` was written under. Default: `""`.
#' @param con Optional open DuckDB connection to reuse. Default: open and
#'   close one.
#'
#' @return Character, e.g. `"vintage_20261009"`.
#' @seealso [get_rin_vintages()] for every published vintage.
#' @export
#'
#' @examples
#' \dontrun{
#' latest_rin_vintage()
#' }
latest_rin_vintage <- function(s3_bucket = "cori.data.rin",
                               s3_path_prefix = "",
                               con = NULL) {

  if (is.null(con)) {
    con <- .rin_s3_con(s3_bucket)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  }

  uri <- sprintf("s3://%s/%sdata_processed/_LATEST", s3_bucket, s3_path_prefix)

  tag <- tryCatch(
    DBI::dbGetQuery(con, sprintf(
      "SELECT column0 AS tag FROM read_csv('%s', header = false);", uri
    ))$tag,
    error = function(e) stop(sprintf(
      paste0("Could not read _LATEST from %s: %s\n",
             "Has the parquet been published under the same s3_path_prefix?"),
      uri, conditionMessage(e)
    ), call. = FALSE)
  )

  tag <- trimws(tag[1])
  if (!grepl("^vintage_[0-9]{8}$", tag)) {
    stop("Unexpected _LATEST content: '", tag, "' (expected vintage_YYYYMMDD)",
         call. = FALSE)
  }
  tag
}


#' List the published vintages of rin_service_areas on S3
#'
#' One row per vintage whose `rin_service_areas.parquet` exists under
#' `data_processed/`, newest first. Pass a `vintage` value to
#' [get_rin_service_areas()] or [rin_service_areas_tbl()] to read that vintage
#' rather than the one `_LATEST` points at (see [latest_rin_vintage()]).
#'
#' `modified` is when that vintage's parquet was last written to S3, as
#' reported by S3 (`LastModified`), and prints in your session's time zone.
#' Re-publishing a vintage overwrites its parquet, so it reflects the most
#' recent write rather than the first.
#'
#' Requires valid IAM credentials configured locally -- see
#' [get_rin_service_areas()].
#'
#' @inheritParams latest_rin_vintage
#'
#' @return A data.frame with columns `vintage` (character, e.g. `"20261011"`)
#'   and `modified` (`POSIXct`). Zero rows, both columns present, when nothing
#'   has been published.
#' @export
#'
#' @examples
#' \dontrun{
#' get_rin_vintages()
#' get_rin_service_areas(vintage = get_rin_vintages()$vintage[2])
#' }
get_rin_vintages <- function(s3_bucket = "cori.data.rin",
                             s3_path_prefix = "") {

  if (!cori.data.s3::has_local_aws_credentials()) {
    stop("No local AWS credentials found. The ", s3_bucket, " bucket is ",
         "private and is not available through credential vending, so ",
         "listing it requires valid IAM credentials in ~/.aws/credentials or ",
         "in AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY.", call. = FALSE)
  }

  prefix <- sprintf("%sdata_processed/", s3_path_prefix)
  objs   <- cori.data.s3::list_s3_objects(s3_bucket, prefix = prefix)

  rel   <- substring(objs$key, nchar(prefix) + 1)
  hit   <- grepl("^vintage_[0-9]{8}/rin_service_areas\\.parquet$", rel)
  found <- data.frame(
    vintage  = substr(rel[hit], nchar("vintage_") + 1, nchar("vintage_") + 8),
    modified = as.POSIXct(objs$last_modified[hit]),
    stringsAsFactors = FALSE
  )

  found <- found[order(found$vintage, decreasing = TRUE), , drop = FALSE]
  rownames(found) <- NULL
  found
}


#' Lazy table over rin_service_areas on S3
#'
#' Returns a `dbplyr` lazy table over `rin_service_areas.parquet` for one
#' vintage, without the `geometry` column. Nothing is read until the query is
#' collected, and `dplyr` verbs piped onto it are translated to SQL, so
#' `filter()` predicates and the selected columns are pushed down into the
#' parquet scan -- only the column chunks and row groups actually needed are
#' fetched from S3. Prefer this to [get_rin_service_areas()] whenever you want
#' a subset of a vintage.
#'
#' The caller owns the connection. A lazy table stops working once its
#' connection is closed, so this cannot clean up after itself: either pass an
#' open `con` and close it yourself, or close the one this opens, which is
#' reachable with `dbplyr::remote_con()`. The connection is set to read
#' parquet without GeoParquet conversion
#' (`SET enable_geoparquet_conversion = false`), including one you pass in.
#' For geometry, use `get_rin_service_areas(geom = TRUE)`; for an open-ended
#' query with DuckDB's default settings, use [read_rin_from_s3()].
#'
#' Requires valid IAM credentials configured locally -- see
#' [get_rin_service_areas()].
#'
#' @inheritParams get_rin_service_areas
#' @param con Optional open DuckDB connection to reuse. Default: open one,
#'   which the caller must then close.
#'
#' @return A `tbl_dbi` lazy table.
#' @export
#'
#' @examples
#' \dontrun{
#' rin <- rin_service_areas_tbl(latest_only = TRUE)
#' on.exit(DBI::dbDisconnect(dbplyr::remote_con(rin), shutdown = TRUE))
#'
#' rin |>
#'   dplyr::filter(statefp == "46") |>
#'   dplyr::select(rin_community, county, year_joined) |>
#'   dplyr::collect()
#' }
rin_service_areas_tbl <- function(vintage        = "latest",
                                  latest_only    = FALSE,
                                  s3_bucket      = "cori.data.rin",
                                  s3_path_prefix = "",
                                  con            = NULL) {

  owned <- is.null(con)
  if (owned) con <- .rin_s3_con(s3_bucket)

  tryCatch({
    vintage_tag <- .rin_resolve_vintage(vintage, s3_bucket, s3_path_prefix, con)

    uri <- sprintf("s3://%s/%sdata_processed/%s/rin_service_areas.parquet",
                   s3_bucket, s3_path_prefix, vintage_tag)

    .rin_plain_parquet(con)

    lazy_tbl <- dplyr::tbl(con, dplyr::sql(.rin_service_areas_sql(con, uri, geom = FALSE)))

    if (latest_only) {
      lazy_tbl <- dplyr::filter(lazy_tbl, latest_version)
    }

    lazy_tbl
  }, error = function(e) {
    # Opened here, so it is this function's to clean up on the way out.
    if (owned) DBI::dbDisconnect(con, shutdown = TRUE)
    stop(e)
  })
}


#' Get RIN service areas from S3
#'
#' Reads `rin_service_areas.parquet` for one vintage from the private
#' `cori.data.rin` bucket. By default (`geom = FALSE`) it returns a plain
#' data.frame without the `geometry` column, with the same columns and types as
#' the `rin_service_areas` data object shipped with this package; with
#' `geom = TRUE` it returns an `sf` object with the county polygons. The
#' `_LATEST` pointer decides which vintage is read by default.
#'
#' Either way the parquet is read with GeoParquet conversion off
#' (`SET enable_geoparquet_conversion = false`), so `geometry` arrives as WKB
#' bytes: DuckDB refuses the GeoParquet metadata of vintages through 20261030,
#' and from 20261127 converts `geometry` to a GEOMETRY type the R duckdb
#' client cannot return. With `geom = TRUE` the WKB is turned into `sf`
#' polygons in the CRS the file's GeoParquet metadata declares. For a query
#' with DuckDB's default settings, use [read_rin_from_s3()].
#'
#' Unlike the packaged `rin_service_areas` object -- a snapshot frozen at the
#' last package build -- this reads whatever the pipeline published most
#' recently.
#'
#' This collects the whole vintage. To pull a subset, pipe `dplyr` verbs onto
#' [rin_service_areas_tbl()] instead and let the filters push down into the
#' parquet scan.
#'
#' `latest_version` and `primary_county_flag` are logical (`TRUE`/`FALSE`). Older
#' vintages store them as `"Yes"`/`"No"`; those are converted on read, so every
#' vintage returns the same types.
#'
#' The bucket is private and is not available through the credential-vending
#' endpoint, so reading it requires valid IAM credentials configured locally,
#' in `~/.aws/credentials` or in the `AWS_ACCESS_KEY_ID` /
#' `AWS_SECRET_ACCESS_KEY` environment variables.
#'
#' @param vintage Character. `"latest"` (default) to follow `_LATEST`, or a
#'   date stamp such as `"20261009"` (or `"vintage_20261009"`).
#' @param latest_only Logical. Keep only current records
#'   (`latest_version` is `TRUE`). Default: `FALSE`, i.e. the full version
#'   history.
#' @param geom Logical. `FALSE` (default): drop `geometry` and return a plain
#'   data.frame. `TRUE`: return an `sf` object with `geometry` as county
#'   polygons.
#' @param s3_bucket Character. S3 bucket. Default: `"cori.data.rin"`.
#' @param s3_path_prefix Character. Optional prefix, e.g. `"test/"`. Default:
#'   `""`.
#'
#' @return One row per community, county and version: a data.frame, or an `sf`
#'   object when `geom = TRUE`.
#' @export
#'
#' @examples
#' \dontrun{
#' rin <- get_rin_service_areas()
#' current <- get_rin_service_areas(latest_only = TRUE)
#' current_sf <- get_rin_service_areas(latest_only = TRUE, geom = TRUE)
#' }
get_rin_service_areas <- function(vintage        = "latest",
                                  latest_only    = FALSE,
                                  geom           = FALSE,
                                  s3_bucket      = "cori.data.rin",
                                  s3_path_prefix = "") {

  stopifnot(is.logical(geom), length(geom) == 1L, !is.na(geom))

  con <- .rin_s3_con(s3_bucket)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  vintage_tag <- .rin_resolve_vintage(vintage, s3_bucket, s3_path_prefix, con)

  if (geom) {
    uri <- sprintf("s3://%s/%sdata_processed/%s/rin_service_areas.parquet",
                   s3_bucket, s3_path_prefix, vintage_tag)
    .rin_plain_parquet(con)
    # Wrapped so the filter sees latest_version after the legacy "Yes"/"No"
    # conversion, not the stored string.
    sql <- sprintf("SELECT * FROM (%s)%s", .rin_service_areas_sql(con, uri, geom = TRUE),
                   if (latest_only) " WHERE latest_version" else "")
    df <- .rin_as_sf(DBI::dbGetQuery(con, sql), .rin_parquet_crs(con, uri))
  } else {
    lazy_tbl <- rin_service_areas_tbl(
      vintage        = vintage_tag,
      latest_only    = latest_only,
      s3_bucket      = s3_bucket,
      s3_path_prefix = s3_path_prefix,
      con            = con
    )
    df <- as.data.frame(dplyr::collect(lazy_tbl))
  }

  message(sprintf("cori.data.rin: %s | %s rows", vintage_tag,
                  format(nrow(df), big.mark = ",")))
  df
}


#' Query a vintage of rin_service_areas on S3
#'
#' Runs `SELECT <select> FROM read_parquet(<vintage>) [WHERE <filters>]`
#' against one vintage's `rin_service_areas.parquet` and returns the result,
#' for queries the other readers do not cover. The connection keeps DuckDB's
#' default settings: unlike [get_rin_service_areas()] and
#' [rin_service_areas_tbl()], GeoParquet conversion stays on, and nothing is
#' converted on read (older vintages keep `latest_version` and
#' `primary_county_flag` as `"Yes"`/`"No"`).
#'
#' With conversion on, DuckDB reads `geometry` as its GEOMETRY type. The R
#' duckdb client (1.5) cannot return that type, so leave `geometry` out of
#' `select` (e.g. `"* EXCLUDE (geometry)"`) unless your duckdb returns it.
#' Vintages through 20261030 carry GeoParquet metadata DuckDB refuses, so
#' with conversion on they cannot be read here at all; use
#' [get_rin_service_areas()] for those.
#'
#' Requires valid IAM credentials configured locally -- see
#' [get_rin_service_areas()].
#'
#' @inheritParams get_rin_service_areas
#' @param select Character. The SELECT list, as SQL. Default: `"*"`.
#' @param filters Character. A WHERE condition, as SQL, or `NULL` (default)
#'   for every row. Several conditions are joined with `AND`.
#'
#' @return A data.frame.
#' @export
#'
#' @examples
#' \dontrun{
#' read_rin_from_s3(select = "* EXCLUDE (geometry)", filters = "latest_version")
#'
#' read_rin_from_s3(
#'   select  = "rin_community, county, year_joined",
#'   filters = c("latest_version", "statefp = '46'")
#' )
#' }
read_rin_from_s3 <- function(vintage        = "latest",
                             select         = "*",
                             filters        = NULL,
                             s3_bucket      = "cori.data.rin",
                             s3_path_prefix = "") {

  con <- .rin_s3_con(s3_bucket)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  vintage_tag <- .rin_resolve_vintage(vintage, s3_bucket, s3_path_prefix, con)
  uri <- sprintf("s3://%s/%sdata_processed/%s/rin_service_areas.parquet",
                 s3_bucket, s3_path_prefix, vintage_tag)

  sql <- sprintf("SELECT %s FROM read_parquet('%s')", select, uri)
  if (length(filters) > 0) {
    sql <- paste(sql, "WHERE", paste(sprintf("(%s)", filters), collapse = " AND "))
  }
  df <- DBI::dbGetQuery(con, sql)

  message(sprintf("cori.data.rin: %s | %s rows", vintage_tag,
                  format(nrow(df), big.mark = ",")))
  df
}
