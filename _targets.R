library(targets)

tar_option_set(
  packages = c(
    "cori.data.cisco",
    "cori.data.coursera",
    "cori.db",
    "cori.data.s3",
    "cori.utils",
    "DBI",
    "dplyr",
    "googlesheets4",
    "httr2",
    "jsonlite",
    "purrr",
    "readxl",
    "rlang",
    "tidygeocoder",
    "tidyr",
    "stringr",
    "sf"
  )
)

tar_source(files = c("R/monday_api.R", "R/load_data.R", "R/write_rin_to_s3.R"))

# setup_dir()
if (! file.exists("data/")) dir.create("data/")

list(
  ### OLD ---
  # tar_target(rin_service_areas_url, c("https://docs.google.com/spreadsheets/d/1Qv3nyQ4GrkhIxVs1uEOgN5tfFLtdt_MA71BquPQDGmw")),
  # tar_target(rin_service_areas, load_rin_service_areas(rin_service_areas_url)),

  ### NEW ---
  tar_target(params_file, command = "params.yml", format = "file"),
  tar_target(global_params, cori.utils::get_params("global", params_file)),
  tar_target(sheet_id, googlesheets4::as_sheets_id(global_params$sheet_url)),
  tar_target(all_sheet_names, googlesheets4::sheet_names(sheet_id)),

  # One-time migration: augment existing package data with monday_id
  # tar_target(
  #   rin_service_areas_with_monday_id,
  #   augment_with_monday_id(global_params, cori.data.rin::rin_service_areas)
  # ),

  # The version history new snapshots append to is data/rin_service_areas.rda,
  # read straight from this project -- which is also the file that
  # rin_service_areas_package (below) rewrites, so it is the working copy
  # rather than whatever snapshot the installed package carries. Each run
  # appends the full current set; see load_rin_service_areas() STEP 3/4.
  # Not a format = "file" target on purpose: this
  # target already runs on every pass, and tracking a file the pipeline itself
  # rewrites would invalidate it on each run for no benefit.
  tar_target(rin_service_areas,
    load_rin_service_areas(global_params, load_rin_service_areas_rda()),
    cue = tar_cue(mode = "always")
  ),
  tar_target(rin_service_areas_sf, load_rin_service_areas_sf(rin_service_areas)),
  tar_target(rin_service_areas_package, 
    save_data_to_package(rin_service_areas_sf |> sf::st_drop_geometry(), "data/rin_service_areas.rda"), 
    format = "file"
  ),

  tar_target(rin_service_areas_db, (function (schema_name, table_name, dta) {
    con <- cori.db::connect_to_db(schema_name)
    on.exit(DBI::dbDisconnect(con))
    # The DB table holds current records only (history stays in the package data and S3 outputs)
    dta <- dplyr::filter(dta, `latest_version`)
    result <- cori.db::write_db(con, table_name, dta, overwrite = TRUE, spatial = TRUE)
    if (result == table_name) return(dta)
    else return(NULL)
  })("rin", "rin_service_areas", rin_service_areas_sf)),

  ## This is handled in impact_metrics project (ruralinnovation/proj_cori_impact_metrics)
  # tar_target(rin_service_areas_tableau_db, save_data_to_db_instance("tableau", "rin", "rin_service_areas", rin_service_areas_db)),

  tar_target(
    rin_service_areas_geojson,
    write_data_to_geojson(rin_service_areas_sf, here::here("data/rin_service_areas.geojson")),
    format = "file"
  ),

  tar_target(rin_service_areas_geojson_file, command = rin_service_areas_geojson, format = "file"),

  # Write rin_service_areas_sf out as GeoParquet 1.x with GDAL's Parquet driver.
  # sfarrow::st_write_parquet wrote a pre-1.0 draft of the "geo" metadata
  # ("schema_version": "0.1.0", no "version", CRS as WKT), which DuckDB rejects
  # ("Geoparquet metadata does not have a version"). The Parquet driver needs an
  # sf built against a GDAL that has it (e.g. Homebrew's gdal; the CRAN macOS
  # binary's bundled GDAL does not). WRITE_COVERING_BBOX=NO keeps the column set
  # unchanged (no extra bbox struct column for readers such as hyparquet).
  tar_target(
    rin_service_areas_parquet,
    {
      stopifnot("sf's GDAL has no Parquet driver" = "Parquet" %in% sf::st_drivers()$name)
      file_path <- here::here("data/rin_service_areas.parquet")
      sf::st_write(rin_service_areas_sf, file_path, driver = "Parquet",
                   layer_options = "WRITE_COVERING_BBOX=NO",
                   delete_dsn = TRUE, quiet = TRUE)
      file_path
    },
    format = "file"
  ),

  tar_target(rin_service_areas_parquet_file, command = rin_service_areas_parquet, format = "file"),
  # # Read GeoParquet Ex.
  # library(arrow)
  # library(sf)
  # library(targets)

  # geoparquet_file <- tar_read(rin_service_areas_parquet_file)

  # dta <- arrow::read_parquet(geoparquet_file)

  # class(dta)
  # # [1] "tbl_df"     "tbl"        "data.frame"

  # class(dta$geometry)
  # # [1] "arrow_binary"  "blob"          "vctrs_list_of" "vctrs_vctr"    "list"

  # library(geoarrow)  # <- This registers new S3 methods
  # class(dta$geometry)  
  # # [1] "arrow_binary"  "blob"          "vctrs_list_of" "vctrs_vctr"    "list" 

  # dta_sf <- sf::st_as_sf(dta)
  # # ^^ Calls: st_as_sf.geoarrow_vctr() method (from geoarrow) on dta$geometry
  # class(dta_sf)
  # # [1] "sf"         "tbl_df"     "tbl"        "data.frame"

  # class(dta_sf$geometry)
  # # [1] "sfc_MULTIPOLYGON" "sfc" 

  # library(sfarrow)
  # dta_sf <- st_read_parquet(geoparquet_file)

  # class(dta_sf)
  # # [1] "sf"         "data.frame"

  # class(dta_sf$geometry)
  # # [1] "sfc_MULTIPOLYGON" "sfc" 

  # S3 uploads - cori-risi-apps bucket
  tar_target(rin_service_areas_apps_dev, write_data_to_s3("cori-risi-apps", "rin_service_areas.geojson", rin_service_areas_geojson_file, s3_prefix = "dev/cori.data.rin/")),

  tar_target(rin_service_areas_apps_test, write_data_to_s3("cori-risi-apps", "rin_service_areas.geojson", rin_service_areas_geojson_file, s3_prefix = "test/cori.data.rin/")),

  # S3 uploads - cori.data.kb* buckets
  tar_target(rin_service_areas_geojson_s3, write_data_to_s3("cori.agent.kb", "rin_service_areas.geojson", rin_service_areas_geojson_file)),

  tar_target(rin_service_areas_geojson_s3_test, write_data_to_s3("cori.agent.kb-test", "rin_service_areas.geojson", rin_service_areas_geojson_file, s3_prefix = "test/data/")),

  tar_target(rin_service_areas_parquet_s3, write_data_to_s3("cori.agent.kb", "rin_service_areas.parquet", rin_service_areas_parquet_file)),

  tar_target(rin_service_areas_parquet_s3_test, write_data_to_s3("cori.agent.kb-test", "rin_service_areas.parquet", rin_service_areas_parquet_file, s3_prefix = "test/data/")),

  # S3 upload - cori.data.rin bucket: data_processed/vintage_YYYYMMDD/ + data_processed/_LATEST
  tar_target(
    rin_service_areas_parquet_s3_versioned,
    write_rin_service_areas_to_s3(
      rin_service_areas_parquet_file,
      s3_bucket = global_params$s3_bucket,
      s3_path_prefix = global_params$s3_path_prefix,
      overwrite = TRUE
    )
  ),

  # RIN Map Data Pipeline (sourced from Comms Google Sheet)
  tar_target(comms_communities, load_comms_communities(global_params), cue = tar_cue(mode = "always")),

  tar_target(rin_map_geocoded, geocode_rin_map_data(comms_communities, rin_service_areas)),

  tar_target(rin_map_json, write_rin_map_json(rin_map_geocoded, here::here("data/rin_map.json"))),

  tar_target(rin_map_json_file, command = rin_map_json, format = "file"),

  # S3 uploads - cori-risi-apps bucket
  tar_target(rin_map_json_apps_dev, write_data_to_s3("cori-risi-apps", "rin_map.json", rin_map_json_file, s3_prefix = "dev/cori.data.rin/")),

  tar_target(rin_map_json_apps_test, write_data_to_s3("cori-risi-apps", "rin_map.json", rin_map_json_file, s3_prefix = "test/cori.data.rin/")),

  # S3 uploads - cori.agent.kb* buckets
  tar_target(rin_map_json_s3, write_data_to_s3("cori.agent.kb", "rin_map.json", rin_map_json_file, s3_prefix = "dev/data/")),

  tar_target(rin_map_json_s3_test, write_data_to_s3("cori.agent.kb-test", "rin_map.json", rin_map_json_file, s3_prefix = "test/data/"))
)
