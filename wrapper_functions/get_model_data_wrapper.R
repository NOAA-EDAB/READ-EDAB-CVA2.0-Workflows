#' @title Pull MOM6 Hindcast or Forecast Data
#' @description A wrapper function that pulls, averages, and normalizes the MOM6 hindcast or forecast data and saves the output from each step. This function adds log functionality to help with batch runs and running the encompassing functions in parallel. Note that unlike similar functions, there is no skip functionality since this function is meant to only be run once.
#'
#' @details
#' Note that this wrapper normalizes the data by the produced averages and standard deviations (i.e. the timeseries is normalized by its own average and standard deviation). If you wish to normalize the data by a different average/standard deviation (i.e. you want to normalize a forecast timeseries by a hindcast average/standard deviation), it is recommended to load the desired raw, average, and standard deviation data into your environment and run \code{normalize_model_data} separately.
#'
#' @param source 'hindcast' or 'forecast' to determine which MOM6 data to pull
#' @param var_name long variable name to pull. Must match names in the 'cefi_long_name' column provided JSON table
#' @param short_name a shorthand name for \code{var_name}. Used for saving data
#' @param json_url URL pointing to JSON table variable lists for desired MOM6 run type and domain
#' @param release release code. Must match one of the options in the 'cefi_release' column in provided JSON table
#' @param init initialization code. Must match one of the options in the 'cefi_init_date' column in provided JSON table. For forecast only
#' @param spatial_temporal TRUE/FALSE to determine method for normalizing. If TRUE, normalization is spatially and temporally explicit. If FALSE, normalization occurs using averages/standard deviations calculated across space and time
#' @param mask_bathy TRUE/FALSE indicating whether or not to use bathymetry data as a mask for raw data
#' @param bathy a spatRaster of bathymetry data. Must be same extent as results from pull_mom6_hindcast/forecast
#' @param bathy_range a vector containing the minimum and maximum desired bathymetry values
#' @param force_overwrite TRUE/FALSE designating whether or not to force the function to overwrite the existing file. Overrides skip and sets skip = FALSE. Defaults to FALSE.

#' @return the output from \code{normalize_model_data} - a list whose length is equal to the number of variables supplied, where each item in the list is a spatRaster of data associated with that variable, with the number of layers equal to the number of time steps available. The function also saves the output from each step - see the package website for necessary directory set up.

get_model_data_wrapper <- function(
  source,
  var_name,
  short_name,
  json_url,
  release,
  init,
  spatial_temporal,
  mask_bathy,
  bathy,
  bathy_range,
  force_overwrite = FALSE
) {
  #step 0 - set up logging & suffixes
  suffix <- if (spatial_temporal) "" else "_global"
  bathy_suffix <- if (mask_bathy) "masked" else ""
  init_suffix <- if (source == 'forecast') paste0("_", init) else ""

  #check for log directory
  if (
    !dir.exists(
      here::here("SDMs", 'logs')
    )
  ) {
    dir.create(
      here::here("SDMs", 'logs'),
      recursive = TRUE
    )
  }

  log_path <-
    here::here("SDMs", 'logs', paste0('mom6_', source, '.log'))
  logger::log_appender(logger::appender_file(log_path))
  logger::log_info("Starting variable: {short_name} using source: {source}")

  # Define the raw file path up front to check for its existence
  raw_filename <-
    here::here(
      "SDMs/Data/MOM6",
      paste0(
        'raw_MOM6_',
        short_name,
        '_',
        source,
        '_',
        release,
        init_suffix,
        suffix,
        '.tif'
      )
    )

  # --- CHECKPOINT CHECK: Skip Pulling if Raw File Exists ---
  if (file.exists(raw_filename) && !force_overwrite) {
    logger::log_info(
      "{short_name} ({source}): Raw file already exists. Skipping download/pull step."
    )

    raw_data <- tryCatch(
      {
        terra::rast(raw_filename)
      },
      error = function(e) {
        logger::log_error(
          "Failed to read existing raw file {raw_filename}: {e$message}. Attempting re-download."
        )
        NULL
      }
    )
  } else {
    raw_data <- NULL
  }

  # --- Step 1: Dynamic Data Pulling (Only runs if file doesn't exist OR force_overwrite = TRUE) ---
  if (is.null(raw_data)) {
    if (force_overwrite && file.exists(raw_filename)) {
      logger::log_info(
        "{short_name} ({source}): Raw file exists, but force_overwrite = TRUE. Re-downloading..."
      )
    } else {
      logger::log_info(
        "{short_name} ({source}): Raw file not found. Beginning download..."
      )
    }
    raw_data <- tryCatch(
      {
        switch(
          tolower(source),
          "hindcast" = {
            pull_mom6_hindcast(
              var_url = json_url,
              req_var = var_name,
              release = release
            )
          },
          "forecast" = {
            pull_mom6_forecast(
              var_url = json_url,
              req_var = var_name,
              release = release,
              init = init
            )
          },
          # Default fallback error if you pass a typo
          stop(paste("Unknown data source specified:", source))
        )
      },
      error = function(e) {
        logger::log_error(
          "Failed to pull data for {short_name} from {source}: {e$message}"
        )
        return(NULL)
      }
    )

    # If the pull failed completely, exit early
    if (is.null(raw_data)) {
      return(NULL)
    }

    # Save the processed raw raster to disk
    #dir.create(dirname(raw_filename), recursive = TRUE, showWarnings = FALSE)
    switch(
      tolower(source),
      "hindcast" = {
        terra::writeRaster(raw_data, filename = raw_filename, overwrite = TRUE)
        logger::log_info("{short_name} raw {source} data saved to disk")
      },
      "forecast" = {
        r <- raw_data$raw
        terra::writeRaster(
          r,
          filename = here::here(
            'SDMs/Data/MOM6/raw_MOM6_',
            paste0(
              short_name,
              '_',
              source,
              '_',
              release,
              init_suffix,
              suffix,
              '_ensembles.tif'
            )
          ),
          overwrite = TRUE
        )

        a <- raw_data$average
        terra::writeRaster(
          a,
          filename = here::here(
            './Data/MOM6/raw_MOM6_',
            paste0(
              short_name,
              '_',
              source,
              '_',
              release,
              init_suffix,
              suffix,
              '_average.tif'
            )
          ),
          overwrite = TRUE
        )
        logger::log_info("{short_name} raw {source} data saved to disk")
      },
      # Default fallback error if you pass a typo
      stop(paste("Unknown data source specified:", source))
    )
  }

  if (source == 'forecast') {
    ##assume you want to move forward with the average of the ensembles
    raw_data <- raw_data$average
  }

  # Step 1.5 - mask raw data if necessary BEFORE normalizing
  if (mask_bathy) {
    # CRITICAL FIX: Unwrap the bathymetry raster inside the worker
    if (inherits(bathy, "PackedSpatRaster")) {
      bathy <- terra::unwrap(bathy)
    }
    #reproject because there are slight differences in resolution/extent for some reason, especially with the forecasts
    bathy_aligned <- terra::resample(bathy, raw_data, method = "bilinear")

    raw_data <- terra::ifel(
      bathy_aligned <= bathy_range[1] | bathy_aligned > bathy_range[2],
      NA,
      raw_data
    )
    logger::log_info(
      "{short_name} raw {source} data masked with bathymetry between {bathy_range[1]} and {bathy_range[2]}"
    )
  }

  # --- Step 2 & 3: Avg and SD (Will recalculate downstream data using the loaded/pulled raw_data) ---
  avg_data <- avg_model_data(raw_data, spatial_temporal = spatial_temporal)
  sd_data <- sd_model_data(raw_data, spatial_temporal = spatial_temporal)

  if (spatial_temporal) {
    terra::writeRaster(
      avg_data,
      filename = here::here(
        "SDMs/Data/MOM6",
        paste0(
          'avg_',
          short_name,
          '_',
          source,
          '_',
          release,
          init_suffix,
          suffix,
          '.tif'
        )
      ),
      overwrite = TRUE
    )
    terra::writeRaster(
      sd_data,
      filename = here::here(
        "SDMs/Data/MOM6",
        paste0(
          'sd_',
          short_name,
          '_',
          source,
          '_',
          release,
          bathy_suffix,
          init_suffix,
          suffix,
          '.tif'
        )
      ),
      overwrite = TRUE
    )
  } else {
    saveRDS(
      avg_data,
      file = here::here(
        "SDMs/Data/MOM6",
        paste0(
          'avg_',
          short_name,
          '_',
          source,
          '_',
          release,
          bathy_suffix,
          init_suffix,
          suffix,
          '.rds'
        )
      )
    )
    saveRDS(
      sd_data,
      file = here::here(
        "SDMs/Data/MOM6",
        paste0(
          'sd_',
          short_name,
          '_',
          source,
          '_',
          release,
          bathy_suffix,
          init_suffix,
          suffix,
          '.rds'
        )
      )
    )
  }
  logger::log_info("{short_name} average and standard deviations saved")

  # --- Step 4: Normalize ---
  norm_data <- normalize_model_data(
    raw = raw_data,
    avg = avg_data,
    sd = sd_data,
    spatial_temporal = spatial_temporal
  )

  norm_filename <-
    here::here(
      "SDMs/Data/MOM6",
      paste0(
        'norm_',
        short_name,
        '_',
        source,
        '_',
        release,
        bathy_suffix,
        init_suffix,
        suffix,
        '.tif'
      )
    )
  terra::writeRaster(norm_data, filename = norm_filename, overwrite = TRUE)

  logger::log_info("{short_name} data normalized and saved")

  return(norm_data)
} #end function
