#' @title Plot SDM Results
#' @description A wrapper function for \code{plot_sdm}, \code{plot_effort}, and \code{plot_variable_radars}
#'
#' @param spp species name. Used to pull correct data and save outputs in species-specific folders.
#' @param model Model name to plot. One of the following: gam, maxent, brt, sdmtmb, ensemble
#' @param hindcast_release MOM6 release codes for the (f)orecast and (h)indcasts used. Used to pull correct variable exposures
#' @param type 'hindcast' or 'forecast' to determine which MOM6 data to pull
#' @param release release code. Must match one of the options in the 'cefi_release' column in provided JSON table
#' @param init initialization code. Must match one of the options in the 'cefi_init_date' column in provided JSON table. For forecast only
#' @param spatial_temporal TRUE/FALSE to determine method for normalizing. If TRUE, normalization is spatially and temporally explicit. If FALSE, normalization occurs using averages/standard deviations calculated across space and time
#' @param mask_bathy TRUE/FALSE indicating whether or not to use bathymetry data as a mask for raw data
#' @param rm_corr TRUE/FALSE indicating whether or not correlated environmental covariates were removed. Helps to pull correct training/test dataframes
#' @param training_years vector with length equal to 2, indicating the maximum and minimum years that identify the desired training datasets
#' @param component_models Component model names to use in the ensemble. must match the names of files in the evaluations folder. Used to pull tthet correct model variable importances for the variable importance radar plots 
#' @param var_names variable names to include in variable importance radar plots. must match column names in the training dataset
#' @param coastline shapefile used to plot land in model prediction plots
#' @param bathymetry spatRaster file of bathymetry data; used to plot bathymetry in stock boundary plots
#'
#' @return no returns; figures saved in desired folder. See spatialcva package for details. 
#'
plot_sdm_wrapper <- function(
  spp,
  models,
  type = 'hindcast',
  release,
  init = NULL,
  spatial_temporal = FALSE,
  mask_bathy = TRUE,
  rm_corr = TRUE,
  training_years,
  component_models,
  var_names,
  coastline,
  bathymetry
) {
  suffix <- if (spatial_temporal) "" else "_global"
  bathy_suffix <- if (mask_bathy) "_masked" else ""
  corr_suffix <- if (rm_corr) "rmcorr" else ""

  #### 1) Model results
  #### load in data

  #load stocks if available
  if (file.exists(here::here('shpfiles/species_stock_areas/', paste0(spp, '.shp')))) {
    stocks <- terra::vect(
      here::here('shpfiles/species_stock_areas/',
      paste0(spp,
      '.shp'
    )))
  } else {
    stocks <- NULL
  }

  #load maps
  abund <- terra::rast(
    here::here("SDMs",
    spp,
    'output_rasters',
    paste0(
      toupper(model),
      '_',
      type,
      '_',
      release,
      ifelse(type == 'hindcast', paste0(bathy_suffix, suffix), init),
      '.tif'
    )
  ))

  #avg ensemble HSM monthly
  avgHSM <- terra::tapp(
    abund,
    index = rep(1:12, times = terra::nlyr(abund) / 12),
    fun = 'mean'
  ) #average by month => assuming a monthly timeseries
  names(avgHSM) <- month.abb

  #plot monthly maps
  plot_sdms(
    sdm = avgHSM,
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    panel_names = month.abb,
    type = 'model',
    fig_name = 
        here::here("SDMs",
        spp,
        'figures',
        paste0(
          'mean_SDM_monthly_',
          toupper(model),
          '_',
          type,
          '_',
          release,
          ifelse(type == 'forecast', paste0('_', init), '')
        )
      )
    )

  #avg ensemble HSM annually
  avgHSM <- terra::tapp(
    abund,
    index = rep(1:(terra::nlyr(abund) / 12), each = 12),
    fun = 'mean'
  ) #average by year
  names(avgHSM) <- 1993:2023

  #plot annual maps
  #all (pngs will not be good, pdfs will be multi page)
  plot_sdms(
    sdm = avgHSM,
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    panel_names = 1993:2023,
    type = 'model',
    fig_name = 
        here::here("SDMs",
        spp,
        'figures',
        paste0(
          'mean_SDM_annual_',
          toupper(model),
          '_',
          type,
          '_',
          release,
          ifelse(type == 'forecast', paste0('_', init), '')
        )
      )
    )
  
  #by decade
  plot_sdms(
    sdm = avgHSM[[1:10]],
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    panel_names = 1993:2002,
    type = 'model',
    fig_name = 
        here::here("SDMs",
        spp,
        "figures",
        paste0(
          'mean_SDM_annual_1993_2002_',
          toupper(model),
          '_',
          type,
          '_',
          release,
          ifelse(type == 'forecast', paste0('_', init), '')
        )
      )
    )

  plot_sdms(
    sdm = avgHSM[[11:20]],
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    panel_names = 2003:2012,
    type = 'model',
    fig_name = 
        here::here("SDMs",
        spp,
        "figures",
        paste0(
          'mean_SDM_annual_2003_2012_',
          toupper(model),
          '_',
          type,
          '_',
          release,
          ifelse(type == 'forecast', paste0('_', init), '')
        )
      )
    )

  plot_sdms(
    sdm = avgHSM[[21:31]],
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    panel_names = 2013:2023,
    type = 'model',
    fig_name = 
        here::here("SDMs",
        spp,
        "figures",
        paste0(
          'mean_SDM_annual_2013_2023_',
          toupper(model),
          '_',
          type,
          '_',
          release,
          ifelse(type == 'forecast', paste0('_', init), '')
        )
      )
    )

  #### 2 plot residuals
  #load observations
  obs <- utils::read.csv(
    here::here("SDMs",
    spp,
    paste0(
      'fisheries_environment',
      '_',
      corr_suffix,
      '_hindcast_',
      release,
      bathy_suffix,
      suffix,
      '.csv'
    )
  ))

  #plot
  plot_sdms(
    sdm = abund, #need to pass raw data here to match observations/sdm correctly
    obs = obs,
    xy_col = c("grid.lon", "grid.lat"),
    time_col = 'month',
    panel_names = month.abb,
    stocks = stocks,
    coastline = coastline,
    bathymetry = bathymetry,
    type = 'residuals',
    fig_name = 
        here::here("SDMs",
        spp,
        'figures',
        paste0(
          'mean_residuals_',
          toupper(model),
          '_',
          type,
          '_',
          release
        )
      ),
    hist_name =
        here::here("SDMs",
        spp,
        'figures',
        paste0(
          'hist_residuals_',
          toupper(model),
          '_',
          type,
          '_',
          release
        )
      )
    )

  ####3 Plot Variable Importance
  training_name <- 
    here::here('SDMs',
    spp,
    paste0(
      'training_',
      training_years[1],
      '_',
      training_years[2],
      '_',
      corr_suffix,
      '_hindcast_',
      release,
      bathy_suffix,
      suffix,
      '.csv'
    )
  )

  dfT <- utils::read.csv(file.path(training_name))

  #normalized variable importance
  #read in variable importance outputs & create list
  flist <- dir(
    here::here('SDMs', spp, 'model_output/importance'),
    full.names = T,
    pattern = 'rds'
  )
  imp_list <- vector(mode = 'list', length = length(flist))
  for (x in 1:length(flist)) {
    imp <- readRDS(flist[x])
    imp_list[[x]] <- imp
  }
  names(imp_list) <- gsub(
    '.rds',
    '',
    dir(
      here::here('SDMs', spp, 'model_output/importance'),
      full.names = F,
      pattern = 'rds'
    )
  )

  imp_list <- imp_list[names(imp_list) %in% toupper(component_models)]

  weights <- readRDS(here::here('SDMs', spp, 'model_output/ensemble_weights.rds')) #weights

  #pull variable names from mapexp
  dyn_vars <- names(dfT)[names(dfT) %in% var_names]

  #create variable importance
  var_imp <- normalize_variable_importance(
    vars = dyn_vars,
    ens_weights = weights,
    imp_list = imp_list
  )

  #save
  saveRDS(
    var_imp,
      here::here('SDMs',
      spp,
      'model_output',
      'normalized_variable_importance.rds'
    )
  )

  plot_variable_radars(
    variable_importance = var_imp,
    fig_name = here::here('SDMs', spp, 'figures'),
      paste0(
        '/variable_importance_',
        release
      )
    )

  ##make effort plot
  #load in data
  data <- read.csv(here::here(
    "SDMs",
    spp,
    paste0(
      'fisheries_environment_matched_',
      type,
      '_',
      release,
      paste0(bathy_suffix, suffix),
      '.csv'
    )
  ))

  plot_effort(
    data = data,
    year_col = 'year',
    month_col = 'month',
    pa_col = 'pa',
    years = 1993:2023,
    months = 1:12,
    fig_name = here::here('SDMs', spp, 'figures'),
      paste0(
        '/effort_grid_',
        release
      )
    )
}
