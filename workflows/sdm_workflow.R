###building out targets workflow independently of targets
#uses functions built for targets and saves everything in species specific folders

##################################
#####SET UP - LOAD EVERY TIME ####
##################################
here::i_am('workflows/READ-EDAB-CVA2.0-Workflows/workflows/sdm_workflow.R')

### set working directory
setwd(here::here('SDMs'))

### load package
library(spatialcva)

#load additional packages needed for workflows
library(future)
library(furrr)
library(logger)

#create species folders and appropriate subfolders
spp.list <- read.csv(here::here('SDMs/spp_list.csv'))
spp.list$Name <- gsub(' ', '', spp.list$Common.Name)
spp.list <- spp.list[-42, ]

#make directory for each species if it doesn't exist; if directory exists, it is not changed
for (x in 1:nrow(spp.list)) {
  dir.create(here::here('SDMs', spp.list$Name[x]), showWarnings = T) #main folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'input_csvs'),
    showWarnings = T
  )
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'output_rasters'),
    showWarnings = T
  ) #output data folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output'),
    showWarnings = T
  ) #model_output folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output', 'models'),
    showWarnings = T
  ) #model_output/models folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output', 'cvs'),
    showWarnings = T
  ) #model_output/cvs folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output', 'preds'),
    showWarnings = T
  ) #model_output/preds folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output', 'eval_metrics'),
    showWarnings = T
  ) #model_output/eval_metrics folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'model_output', 'importance'),
    showWarnings = T
  ) #model_output/importance folder
  dir.create(
    here::here("SDMs", spp.list$Name[x], 'figures'),
    showWarnings = T
  ) #model_output folder
}


##################################

##############################
#####GET FISHERIES DATA ######
##############################

####1993-2023
#survey data - needs VPN
surv <- standardize_fisheries_data(
  data_type = 'NESurveys',
  channel = dbutils::connect_to_database(
    server = "NEFSC_pw_oraprod",
    uid = "KGALLAGHER"
  ),
  yr_range = c(1993, 2023)
)
write.csv(surv, here::here('SDMs/Data/csvs/standardized/Survey_1993_2023.csv'))

#observer data - needs VPN
obs <- standardize_fisheries_data(
  data_type = 'NEObserver',
  channel = dbutils::connect_to_database(
    server = "NEFSC_pw_oraprod",
    uid = "KGALLAGHER"
  ),
  yr_range = c(1993, 2023)
)
write.csv(obs, here::here('SDMs/Data/csvs/standardized/Observer_1993_2023.csv'))

## State run surveys
#maine/new hampshire
menh <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here(
    'SDMs/Data/csvs/raw/MaineDMR_Trawl_Survey_Tow_Catch_2025-07-17.csv'
  ),
  csv_columns = c(
    'towID',
    'Start_Longitude',
    'Start_Latitude',
    'Start_Date',
    'Number_Caught',
    'Common_Name'
  ),
  yr_range = c(1993, 2023)
)
write.csv(menh, here::here('SDMs/Data/csvs/standardized/MENH_1993_2023.csv'))

#mass
mass <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/MABottom_Trawl_02_2026.csv'),
  csv_columns = c('towID', 'Lon', 'Lat', 'Date', 'Num', 'SCI_NAME'),
  yr_range = c(1993, 2023)
)
write.csv(mass, here::here('SDMs/Data/csvs/standardized/MA_1993_2023.csv'))

#new jersey
nj <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NJOT_Tow_Catch_2025-07-01.csv'),
  csv_columns = c(
    'TOW_ID',
    'START_LON',
    'START_LAT',
    'DATE.FORMAT',
    'NUMBER',
    'LATIN_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(nj, here::here('SDMs/Data/csvs/standardized/NJ_1993_2023.csv'))

#ct
ct <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/CT_Tow_Catch_Feb_2026.csv'),
  csv_columns = c(
    'Sample.Number',
    'Longitude',
    'Latitude',
    'Date',
    'TotalCount',
    'name'
  ),
  yr_range = c(1993, 2023)
)
write.csv(ct, here::here('SDMs/Data/csvs/standardized/CT_1993_2023.csv'))

#delaware
de <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/DE_Tow_Catch_2025-07-18.csv'),
  csv_columns = c('towID', 'LONDD', 'LATDD', 'date', 'number', 'SCI_NAME'),
  yr_range = c(1993, 2023)
)
write.csv(de, here::here('SDMs/Data/csvs/standardized/DE_1993_2023.csv'))

#neamap
neamap <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NEAMAP_Tow_Catch_Feb2026.csv'),
  csv_columns = c(
    'station',
    'lon',
    'lat',
    'date',
    'present_absent',
    'SCI_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(
  neamap,
  here::here('SDMs/Data/csvs/standardized/NEAMAP_1993_2023.csv')
)

#ny
ny <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NYDEC_Tow_Catch_Feb2026.csv'),
  csv_columns = c('STATION', 'LONDD', 'LATDD', 'time', 'Presence', 'COM_NAME'),
  yr_range = c(1993, 2023)
)
write.csv(ny, here::here('SDMs/Data/csvs/standardized/NY_1993_2023.csv'))

####pull in older NEAMAP & MA w/bft
#neamap
neamapBFT <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NEAMAP_Tow_Catch_2025-09-15-wBFT.csv'),
  csv_columns = c(
    'station',
    'lon',
    'lat',
    'date',
    'present_absent',
    'SCI_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(
  neamapBFT,
  here::here('SDMs/Data/csvs/standardized/NEAMAP.BFT_1993_2023.csv')
)

#mass
massBFT <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/MABottom_Trawl_2025-08-6-wBFT.csv'),
  csv_columns = c('towID', 'Lon', 'Lat', 'Date', 'Num', 'SCI_NAME'),
  yr_range = c(1993, 2023)
)
write.csv(
  massBFT,
  here::here('SDMs/Data/csvs/standardized/MA.BFT_1993_2023.csv')
)

###additional smooth dogfish presences from HMS
hmsSD <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/HMS_SmoothDogfish_09-12-25.csv'),
  csv_columns = c('id', 'LON', 'LAT', 'date', 'pa', 'SCI_NAME'),
  yr_range = c(1993, 2023)
)
write.csv(hmsSD, here::here('SDMs/Data/csvs/standardized/HMS_1993_2023.csv'))

##shrimp survey
shrimp <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NEFSC_NShrimp_092025.csv'),
  csv_columns = c(
    'towID',
    'DECDEG_BEGLON',
    'DECDEG_BEGLAT',
    'BEGIN_EST_TOWDATE',
    'EXPCATCHNUM',
    'SCINAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(
  shrimp,
  here::here('SDMs/Data/csvs/standardized/Shrimp_1993_2023.csv')
)

#gom bll
gom <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/GOM_BLLS_092025.csv'),
  csv_columns = c(
    'ID',
    'DECDEG_BEGLON_SET',
    'DECDEG_BEGLAT_SET',
    'startDate',
    'CATCHNUM',
    'COMMON_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(gom, here::here('SDMs/Data/csvs/standardized/GOM.LL_1993_2023.csv'))

#GOP
gop <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/GOP_092025.csv'),
  csv_columns = c(
    'ID',
    'SET_BEGIN_LONG_CONV',
    'SET_BEGIN_LAT_CONV',
    'startDate',
    'NUM_FISH',
    'SPECIES_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(gop, here::here('SDMs/Data/csvs/standardized/GOP_1993_2023.csv'))

#POP
pop <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/POP_092025.csv'),
  csv_columns = c(
    'ID',
    'LONDD',
    'LATDD',
    'startDate',
    'NUM_FISH',
    'SPECIES_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(pop, here::here('SDMs/Data/csvs/standardized/POP_1993_2023.csv'))

#logbooks
log <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/Logbook_122025.csv'),
  csv_columns = c(
    'TRIPN',
    'LONDD',
    'LATDD',
    'DATE',
    'BFT_TOTAL',
    'NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(log, here::here('SDMs/Data/csvs/standardized/LOGBOOK_1993_2023.csv'))

#lps
lps <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/LPS_Oct2025.csv'),
  csv_columns = c(
    'ID',
    'decdeg_lat',
    'decdeg_long',
    'startDate',
    'caught',
    'COMNAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(lps, here::here('SDMs/Data/csvs/standardized/LPS_1993_2023.csv'))

##clam survey
clam <- standardize_fisheries_data(
  data_type = 'CSV',
  csv = here::here('SDMs/Data/csvs/raw/NEFSC_Clam_072026.csv'),
  csv_columns = c(
    'towID',
    'DECDEG_BEGLON',
    'DECDEG_BEGLAT',
    'BEGIN_EST_TOWDATE',
    'EXPCATCHNUM',
    'SCI_NAME'
  ),
  yr_range = c(1993, 2023)
)
write.csv(clam, here::here('SDMs/Data/csvs/standardized/Clam_1993_2023.csv'))


##############################

##############################
#####GET MOM6 DATA ###########
##############################

var.list <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Sea Water Salinity at Sea Floor',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth (delta rho = 0.03)',
    'Diazotroph new (NO3-based) prim. prod. integral in upper 100m',
    'Small phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Medium phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Large phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Small zooplankton nitrogen biomass in upper 100m',
    'Medium zooplankton nitrogen biomass in upper 100m',
    'Large zooplankton nitrogen biomass in upper 100m',
    'Water column net primary production vertical integral',
    'Downward Flux of Particulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)

#load in bathy for masking
staticR <- terra::rast(
  here::here('SDMs/Data/staticVariables_cropped_terra_reproj.tif')
) #staticR
#bathy object = staticR$bathy
bathy <- terra::wrap(staticR$bathy) #this is required because of the way terra holds rasters in memory and how things are distributed in parallel with future_map; the bathy raster gets unwrapped within the wrapper function

plan(multisession, workers = 8)
mom6_results <- future_map(
  1:nrow(var.list),
  ~ get_model_data_wrapper(
    var_name = var.list$Long.Name[.x],
    short_name = var.list$Short.Name[.x],
    json_url = "https://psl.noaa.gov/cefi_portal/data_index/cefi_data_indexing.Projects.CEFI.regional_mom6.cefi_portal.northwest_atlantic.full_domain.hindcast.json",
    release = "r20250715",
    init = NA,
    spatial_temporal = FALSE,
    source = "hindcast",
    mask_bathy = T,
    bathy = bathy,
    bathy_range = c(-1000, 0),
    force_overwrite = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)


##############################

###################################
##### BUILD FISHERIES DATA FRAMES #
###################################
#load new key document to determine which sources should be used for which species
source.key <- read.csv(here::here('SDMs/sources.csv'))
source.names <- colnames(source.key)[-1] #isolate source names
is.obs.key <- c(F, T, F, F, F, F, F, F, F, T, F, F, T, T, T, T, F, F, F) #flags which sources are observer based (ie fisheries dependent datasets)

#build argument matrix to pass along to wrapper function through furrr
args <- NULL
for (x in 1:nrow(spp.list)) {
  sFlag <- unlist(as.vector(source.key[
    which(source.key$Common.Name == spp.list$Common.Name[x]),
    -c(1)
  ])) #pull T/F flags from sources key
  sSources <- source.names[sFlag] #use flags to subset source names
  sObs <- is.obs.key[sFlag] #use flags to subset obs.key
  altNames <- paste(
    spp.list$Common.Name[x],
    spp.list$COM_NAME[x],
    spp.list$Scientific.Name[x],
    spp.list$Alternate.Name[x],
    spp.list$SCI_NAME[x],
    spp.list$SCI_NAME_ALT[x],
    spp.list$SCI_NAME_ALT2[x],
    sep = ','
  )

  a <- data.frame(
    spp = spp.list$Name[x],
    is_obs = sObs,
    source = sSources,
    all_names = altNames
  )
  args <- rbind(args, a)
}
args$source <- paste0(args$source, '_1993_2023')

###example of just one - adding clam dredge survey
args <- args[args$source == 'Clam_1993_2023', ]

plan(multisession, workers = 8)
checks <- future_map(
  1:nrow(args),
  ~ build_df_wrapper(
    csv_name = 'Clam_1993_2023',
    spp = args$spp[.x],
    spp_names = args$all_names[.x],
    is_obs = F,
    skip = F,
    grid = "http://psl.noaa.gov/thredds/dodsC/Projects/CEFI/regional_mom6/cefi_portal/northwest_atlantic/full_domain/hindcast/monthly/regrid/r20250715/tos.nwa.full.hcast.monthly.regrid.r20250715.199301-202312.nc",
    force_overwrite = TRUE
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

### Combine all source data frames for each species
plan(multisession, workers = 8)
combs <- future_map(
  1:nrow(spp.list),
  ~ combine_fisheries_dfs_wrapper(
    name = spp.list$Name[.x],
    skip = F,
    force_overwrite = T
  ),
  .progress = T
)
plan(sequential)


###quick sanity check because the results can get lost in the log - load each csv in and print range - all should be 0-1
flist <- dir(
  path = here::here("SDMs"),
  pattern = 'combined_pa.csv',
  recursive = T,
  full.names = T
)
for (x in 1:length(flist)) {
  r <- read.csv(flist[x])
  print(table(r$pa))
}

###################################

###############################
##### PREPARE DATA FRAMES #####
###############################

var.list <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Sea Water Salinity at Sea Floor',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth (delta rho = 0.03)',
    'Diazotroph new (NO3-based) prim. prod. integral in upper 100m',
    'Small phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Medium phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Large phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Small zooplankton nitrogen biomass in upper 100m',
    'Medium zooplankton nitrogen biomass in upper 100m',
    'Large zooplankton nitrogen biomass in upper 100m',
    'Water column net primary production vertical integral',
    'Downward Flux of Particulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)

statics <- terra::rast(here::here(
  'SDMs/Data/staticVariables_masked_norm_terra.tif'
))
statics <- terra::wrap(statics) #to help with parallelization

feeding <- read.csv(here::here('SDMs/feeding_guilds.csv'))
habitat <- read.csv(here::here('SDMs/habitat_guilds.csv'))

options(future.globals.maxSize = Inf) #remove check for sharing large files so that norm is shared across workers since this is a relatively low memory intensive job otherwise
plan(multisession, workers = 4)
combs <- future_map(
  1:nrow(spp.list),
  ~ merge_fisheries_env_wrapper(
    name = spp.list$Name[.x],
    short_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    all_env = F,
    spp_key = spp.list,
    feed_key = feeding,
    hab_key = habitat,
    add_static = T,
    static_variables = statics,
    rm_corr = T,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    skip = F,
    force_overwrite = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

##############################

##############################
##### MAKE MODELS  ###########
##############################

statics <- terra::wrap(terra::rast(
  here::here('SDMs/Data/staticVariables_masked_norm_terra.tif')
))

var.list <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Sea Water Salinity at Sea Floor',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth (delta rho = 0.03)',
    'Diazotroph new (NO3-based) prim. prod. integral in upper 100m',
    'Small phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Medium phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Large phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Small zooplankton nitrogen biomass in upper 100m',
    'Medium zooplankton nitrogen biomass in upper 100m',
    'Large zooplankton nitrogen biomass in upper 100m',
    'Water column net primary production vertical integral',
    'Downward Flux of Particulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)

#running each model type seperately to help with troubleshooting if needed; plus sdmtmb needs more memory to using less cores in parallel
#going in increasing order of time needed to run

### can pass spp.list$Name directly to future_map, or a subsetted list of names like below to run just a few species
## this subset was made to re-run groundfish and benthic species after the addition of the clam survey dataset
#sppnames <- spp.list$Name[which(spp.list$Habitat.Guild == 'Groundfish' | spp.list$Habitat.Guild == "Benthic")]

#RF
#started: 12:12 PM 7/22
#ended: 3:58 PM 7/22
#runtime: 3 hrs 46 min  = average 40 min per species
#notes: softshell clam failed due to lack of presence data
plan(multisession, workers = 8)
combs <- future_map(
  1:nrow(spp.list),
  ~ component_sdms_wrapper(
    spp = spp.list$Name[.x],
    model = 'rf',
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    all_years = c(1993, 2035),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

###here is an example of how to re-run a portion of the workflow in sequence
## for example, if the variable importance calculation was modified and you only needed to re-run that, you could use the following:
for (x in 1:nrow(spp.list)) {
  spp <- spp.list$Name[x]
  # Define standard paths
  spp_dir <- here::here("SDMs", spp)

  # Load training data
  dfT <- read.csv(here::here(
    spp_dir,
    'training_1993_2019_rmcorr_hindcast_r20250715_masked_global.csv'
  ))

  # Get covariates in dataframe
  static_variables <- terra::unwrap(static_variables)
  d_names <- var.list$Short.Name[var.list$Short.Name %in% names(dfT)]
  s_names <- names(static_variables)[names(static_variables) %in% names(dfT)]
  var_names <- c(d_names, s_names)
  static_variables <- terra::wrap(static_variables)

  load(here::here(spp_dir, 'model_output', 'models', 'RF.rds'))

  imp <- calculate_sdm_variable_importance(
    mod = mod,
    se = dfT,
    pa_col = 'pa',
    xy_col = c("grid.lon", "grid.lat"),
    month_col = 'month',
    year_col = 'year',
    model = 'rf',
    var_names = var_names
  )

  save(imp, file = here::here(spp_dir, 'model_output', 'importance', 'RF.rds'))
  print(x)
}
#this could also easily be done in parallel with a %dopar% or something similar; RF is light and fast enough where it wasn't necessary here.

#BRT
#started: 8:42 AM 7/27
#ended: (approx) 13:00 PM 7/28 (stopped with one model left to go due to adding clam survey)
#runtime: (approx 28 hrs)
plan(multisession, workers = 8)
combs <- future_map(
  1:length(sppnames),
  ~ component_sdms_wrapper(
    spp = sppnames[.x],
    model = 'brt',
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    all_years = c(1993, 2035),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)


#GAM
#started: 4:55 PM 7/22
#ended: 7:45 AM 7/26
#runtime: 86.8 hrs (3.6 days) = average 14.2 hrs per species but a lot of variability
#softshell clam also failed here.
plan(multisession, workers = 8)
combs <- future_map(
  1:length(sppnames),
  ~ component_sdms_wrapper(
    spp = sppnames[.x],
    model = 'gam',
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    all_years = c(1993, 2035),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

#sdmtmb
#this shows an example of how to edit the workflow for a subset of species
sppnames <- spp.list$Name[c(15, 23, 32:42)] #subset the list of names and use that to loop through
plan(multisession, workers = 4)
combs <- future_map(
  1:length(sppnames), #cod was used as a test to troubleshoot new year_range/all_years arguments, so not re-running that one
  ~ component_sdms_wrapper(
    spp = sppnames[.x],
    model = 'sdmtmb',
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    all_years = c(1993, 2035),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

#maxent
#runtime: took a lot longer than anticipated; average run time 39.8 hrs per species. 67 days total in sequence. Approx 11 in parallel by the run times; a bit longer for start/stops.
plan(multisession, workers = 8)
combs <- future_map(
  1:nrow(spp.list),
  ~ component_sdms_wrapper(
    spp = spp.list$Name[.x],
    model = 'maxent',
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    all_years = c(1993, 2035),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

#ENSEMBLE
#runtime: very fast - honestly fast enough to run in sequence with a for loop
plan(multisession, workers = 8)
combs <- future_map(
  1:length(spp.list$Name),
  ~ ensemble_sdms_wrapper(
    spp = spp.list$Name[.x],
    models = c('brt', 'gam', 'maxent', 'sdmtmb'),
    dyn_names = var.list$Short.Name,
    release = 'r20250715',
    spatial_temporal = FALSE,
    mask_bathy = T,
    rm_corr = T,
    static_variables = statics,
    training_years = c(1993, 2019),
    test_years = c(2020, 2023),
    skip = F
  ),
  .progress = T,
  .options = furrr_options(scheduling = FALSE)
)
plan(sequential)

#combine statistics for model reports/reference
#suffixes to help locate correct data
suffix <- if (spatial_temporal) "" else "_global"
bathy_suffix <- if (mask_bathy) "masked" else ""
corr_suffix <- if (rm_corr) "rmcorr" else ""

#subset spp_list to serve as base for csv
sppEval <- spp_list[,
  colnames(spp_list) %in%
    c('Common.Name', 'Managing.Body', 'Feeding.Guild', 'Habitat.Guild')
]

#create null object
sEval <- NULL

component_models <- c('brt', 'gam', 'maxent', 'sdmtmb')
#pull existing metrics calculated and saved in workflow
for (x in 1:nrow(spp_list)) {
  #load in data frame to get the number of presences/absences
  training_name <- here::here(
    'SDMs',
    spp_list$Name[x],
    'training_1993_2019_rmcorr_hindcast_r20250715_masked_global.csv',
  )

  dfT <- utils::read.csv(file.path(training_name))

  n.pres <- length(which(dfT[, 'pa'] == 1))
  n.abs <- length(which(dfT[, 'pa'] == 0))

  #pull in other model AUCs **need to check order of these **
  #load in evaluation metrics
  evalFlist <- dir(
    here::here('SDMs', spp_list$Name[x], 'model_output', 'eval_metrics'),
    pattern = '.rds',
    full.names = T
  )

  #subset list to desired models
  evalFlist <- evalFlist[grepl(
    paste(toupper(c('ensemble', component_models)), collapse = "|"),
    evalFlist
  )]

  #reorder evalFlist to put ensemble last
  evalFlist <- evalFlist[c(1, 3:(length(component_models) + 1), 2)]

  eval <- vector(length = length(evalFlist))
  for (y in 1:length(evalFlist)) {
    if (!is.na(evalFlist[y])) {
      ev <- readRDS(evalFlist[y])
      eval[y] <- ev
    } else {
      eval[y] <- NA
    }
  } #eval is a vector of the component model + ensemble AUCs

  weights <- readRDS(here::here(
    'SDMs',
    spp_list$Name[x],
    'model_output',
    'ensemble_weights.rds'
  )) #weights

  if (length(weights) < length(component_models)) {
    weights <- c(weights, NA) #if weights only has 4 models, append an NA
  }

  #put it all together and add names
  eval <- c(n.pres, n.abs, eval, weights)
  names(eval) <- c(
    'N.PRESENCE',
    'N.ABSENCE',
    'BRT.AUC',
    'GAM.AUC',
    "MAXENT.AUC",
    'SDMTMB.AUC',
    'ENS.AUC',
    'BRT.WT',
    'GAM.WT',
    "MAXENT.WT",
    'SDMTMB.WT'
  )

  #add to sEval
  sEval <- rbind(sEval, eval)
} #end x

sppEval <- cbind(sppEval, sEval)

utils::write.csv(
  sppEval,
  file = 'species_evaluation_metrics.csv',
  row.names = F
)

##############################

##############################
##### PLOT MODEL RESULTS  ####
##############################

#get bathymetry for plotting
statics <- terra::rast(here::here(
  'SDMs/Data/staticVariables_cropped_terra_reproj.tif'
))
bathy <- statics$bathy

#get coastline for plotting
land <- terra::vect(here::here(
  'shpfiles/gshhg-shp-2.3.7/GSHHS_shp/i/GSHHS_i_L1.shp'
))
landNE <- terra::crop(land, bathy)


var.list <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Sea Water Salinity at Sea Floor',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth (delta rho = 0.03)',
    'Diazotroph new (NO3-based) prim. prod. integral in upper 100m',
    'Small phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Medium phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Large phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Small zooplankton nitrogen biomass in upper 100m',
    'Medium zooplankton nitrogen biomass in upper 100m',
    'Large zooplankton nitrogen biomass in upper 100m',
    'Water column net primary production vertical integral',
    'Downward Flux of Particulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)


for (x in 1:nrow(spp.list)) {
  plot_sdm_wrapper(
    spp = spp.list$Name[x],
    model = 'ensemble',
    type = 'hindcast',
    release = 'r20250715',
    init = NULL,
    spatial_temporal = FALSE,
    mask_bathy = TRUE,
    rm_corr = TRUE,
    training_years = c(1993, 2019),
    component_models = c('brt', 'gam', 'maxent', 'sdmtmb'),
    var_names = c(var.list$Short.Name, 'bathy', 'rugosity', 'dist2coast'),
    coastline = landNE,
    bathymetry = bathy
  )
  print(x)
}

##############################

##############################
##### MAKE SDM REPORTS  ######
##############################
library(tinytex)
#if you get an error that a Tex distribution isn't available, re-run this:
#tinytex::install_tinytex()
#can happen if container needs a reboot

### load in metrics, feeding and habitat guilds
metrics <- read.csv(here::here('SDMs/species_evaluation_metrics.csv'))
feeding <- read.csv(here::here('SDMs/feeding_guilds.csv'))
habitat <- read.csv(here::here('SDMs/habitat_guilds.csv'))

### set up variable dataframe
varDF <- data.frame(
  Long.Name = c(
    'Bottom Temperature',
    'Bottom Oxygen',
    'Sea Water Salinity at Sea Floor',
    'Bottom Aragonite Solubility',
    'Sea Surface Temperature',
    'Sea Surface Salinity',
    'Surface pH',
    'Mixed layer depth (delta rho = 0.03)',
    'Diazotroph new (NO3-based) prim. prod. integral in upper 100m',
    'Small phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Medium phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Large phyto. new (NO3-based) prim. prod. integral in upper 100m',
    'Small zooplankton nitrogen biomass in upper 100m',
    'Medium zooplankton nitrogen biomass in upper 100m',
    'Large zooplankton nitrogen biomass in upper 100m',
    'Water column net primary production vertical integral',
    'Downward Flux of Particulate Organic Carbon'
  ),
  Short.Name = c(
    'bottomT',
    'bottomO2',
    'bottomS',
    'bottomArg',
    'surfaceT',
    'surfaceS',
    'surfacepH',
    'MLD',
    'diazPP',
    'smallPP',
    'mediumPP',
    'largePP',
    'smallZoo',
    'mediumZoo',
    'largeZoo',
    'intNPP',
    'POC'
  )
)

### set up data source dataframe
sourceDF <- data.frame(
  Long.Name = c(
    'NEFSC Bottom Trawl',
    'NEFSC Observer Program',
    'Maine-New Hampshire Inshore Trawl Survey',
    'Massachusetts Division of Marine Fisheries Bottom Trawl Survey',
    'Long Island Sound Trawl Survey',
    'New York Nearshore Trawl Survey',
    'New Jersey Ocean Stock Assessment Survey',
    'Delaware State Trawl Surveys',
    'Northeast Area Monitoring and Assessment Program (NEAMAP) and Chesapeake Bay Multispecies Monitoring and Assessment Program (ChesMMAP)',
    'Additional trawl and tagging data from the Highly Migratory Species Program',
    'NEFSC Gulf of Maine Long Line Survey',
    'NEFSC Northern Shrimp Survey',
    'SEFSC Gillnet Observer Program',
    'SEFSC Pelagic Observer Program',
    'SEFSC Logbook Program',
    'NMFS Large Pelagics Survey',
    'Northeast Area Monitoring and Assessment Program (NEAMAP) and Chesapeake Bay Multispecies Monitoring and Assessment Program (ChesMMAP)',
    'Massachusetts Division of Marine Fisheries Bottom Trawl Survey',
    'NEFSC Atlantic Surfclam and Ocean Quahog Survey'
  ),
  Short.Name = c(
    'Survey',
    'Observer',
    'MENH',
    'MA',
    'CT',
    'NY',
    'NJ',
    'DE',
    'NEAMAP',
    "HMS",
    'GOM LL',
    'Shrimp',
    'GOP',
    'POP',
    "LOGBOOK",
    "LPS",
    'NEAMAP-BFT',
    'MA-BFT',
    "Clam"
  )
)

#load in source key
sources <- read.csv(here::here('SDMs/sources.csv'))

#make reports for each species
for (i in 1:nrow(spp.list)) {
  # Extract the current row as a list
  row <- spp.list[i, ]

  message(paste("Currently rendering:", row$Common.Name))

  # Clean species name for file paths (e.g., "Blue Whale" -> "Blue_Whale")
  clean_name <- row$Name

  # Define standard paths
  spp_dir <- here::here('SDMs', clean_name)

  #match to metrics
  mrow <- metrics[which(metrics$Common.Name == row$Common.Name), ]

  ##get list of variables from guilds
  fList <- feeding[, which(names(feeding) == row$Feeding.Guild)]
  fTab <- varDF[varDF$Short.Name %in% fList, ]
  hList <- habitat[, which(names(habitat) == row$Habitat.Guild)]
  hTab <- varDF[varDF$Short.Name %in% hList, ]

  #match to sources
  srow <- sources[which(sources$Common.Name == row$Common.Name), ] #isolate T/F in appropriate row
  srow <- unlist(as.vector(srow[-1]))
  snames <- colnames(sources)[-1][srow] #isolate column names
  sTab <- sourceDF[sourceDF$Short.Name %in% snames, 1] #should be full names of sources

  #pull raw weights instead of weights figure
  mm <- mrow[, grepl('.WT', colnames(metrics))]
  mm <- round(mm, digits = 3)
  mm <- replace(mm, is.na(mm), "Model Did\nNot Converge")
  names(mm) <- gsub('.WT', '', names(mm))

  # 3. Render the report
  quarto::quarto_render(
    input = here::here(
      'workflows/READ-EDAB-CVA2.0-Workflows/workflows/SDM_report_template.qmd'
    ),
    output_file = paste0("SDM_Report_", clean_name, ".pdf"),
    execute_params = list(
      species_name = row$Common.Name,
      fGuild = row$Feeding.Guild,
      hGuild = row$Habitat.Guild,
      fTab = as.data.frame(fTab),
      hTab = as.data.frame(hTab),
      sTab = sTab,
      mTab = mm,
      n_pres = mrow$N.PRESENCE,
      n_abs = mrow$N.ABSENCE,
      # Assuming your PDFs follow a naming convention:
      imp_plot_pdf = here::here(
        spp_dir,
        'figures/variable_importance_radars_r20250715.pdf')
      ),
      results_pdf = here::here(
        spp_dir,
        'figures/mean_SDM_monthly_ENSEMBLE_hindcast_r20250715.pdf'),
      results_decade1_pdf = here::here(
        spp_dir,
        'figures/mean_SDM_annual_1993_2002_ENSEMBLE_hindcast_r20250715.pdf'),
      results_decade2_pdf = here::here(
        spp_dir,
        'figures/mean_SDM_annual_2003_2012_ENSEMBLE_hindcast_r20250715.pdf'),
      results_decade3_pdf = here::here(
        spp_dir,
        'figures/mean_SDM_annual_2013_2023_ENSEMBLE_hindcast_r20250715.pdf'),
      resid_hist = here::here(
        spp_dir,
        'figures/hist_residuals_ENSEMBLE_hindcast_r20250715.pdf'),
      resid_map = here::here(
        spp_dir,
        'figures/mean_residuals_ENSEMBLE_hindcast_r20250715.pdf')
    )

  #move to final folder
  # Determine where Quarto actually saved the file
  rendered_file <- here::here(
    dirname(template),
    paste0("SDM_Report_", clean_name, ".pdf")
  )

  # Define your intended destination
  final_destination <- here::here(
    'SDMs/Reports',
    paste0("SDM_Report_", clean_name, ".pdf")
  )

  # Move to final folder
  file.rename(
    from = rendered_file,
    to = final_destination
  )
} #end i


##############################

############################################
##### CALCULATE/PLOT MODEL CONFIDENCE ######
############################################
##preliminary
###all submitted csvs should be added to the SDMs/ConfidenceScores/Preliminary folder
### make sure to grab only the third tab in the csv - the other two are just instructions; the third one is the only one with data

#create combined data.frame
flist <- dir(
  here::here('SDMs/ConfidenceScores/Preliminary/submitted_csvs'),
  pattern = 'NECVA2.0_Model_Confidence',
  full.names = T
)

template <- read.csv(
  here::here('SDMs/ConfidenceScores/Preliminary/submitted_csvs/TEMPLATE.csv'),
  skip = 2
)
template <- template[, 1:3]

modConf <- NULL
for (x in 1:length(flist)) {
  #load in data frame & clean
  f <- read.csv(flist[x], skip = 2) #remove header when loading in
  f <- f[, 1:3] #remove key in later columns
  #add scorer column in case you want that information
  fname <- gsub('.csv', '', flist[x])
  f$Scorer <- paste(
    strsplit(fname, "_")[[1]][4],
    strsplit(fname, "_")[[1]][5],
    sep = '.'
  )

  ft <- merge(template, f, by = 'Species', all.x = T)

  #append to data.frame
  modConf <- rbind(modConf, ft)
  print(x)
}
#clean up
modConf <- modConf[, c('Species', 'Score.y', 'Scorer')]
colnames(modConf)[2] <- "Score"
modConf$Score <- replace(modConf$Score, modConf$Score == 'no model', NA)
modConf$Score <- as.numeric(modConf$Score)

write.csv(
  modConf,
  file = here::here('SDMs/ConfidenceScores/Preliminary/raw_combined_scores.csv')
) #save for prosperity (the above should be quick but just in case)

#run model.confidence - similar to sensitivity score workflows with lapply
species.data.list <- split(modConf, modConf$Species)
species.conf <- lapply(species.data.list, calculate_model_confidence)
speciesMC <- do.call(rbind, species.conf)
speciesMC$Species <- rownames(speciesMC)
write.csv(
  speciesMC,
  file = here::here('SDMs/ConfidenceScores/Preliminary/mean_sd_scores.csv')
)

#speciesMC <- speciesMC[-which(is.nan(speciesMC$meanConfidence)),]

#make histograms
pdf(
  file = here::here(
    'SDMs/ConfidenceScores/Preliminary/preliminary_histograms.pdf'
  ),
  height = 11,
  width = 8
)
par(mfrow = c(3, 2))
for (x in 1:nrow(speciesMC)) {
  #pull data from mean/sd scores data.frame
  m <- speciesMC[x, 'meanConfidence']
  s <- speciesMC[x, 'sdConfidence']
  sp <- speciesMC[x, 'Species']

  #use species.data.list to subset since that's already done and the list is in the same order as the summary stats spreadsheet
  spDF <- species.data.list[[x]]

  #plot histogram
  hist(
    spDF$Score,
    xlim = c(0, 3),
    breaks = seq(0, 3, by = 1),
    ylim = c(0, 5),
    xlab = '', #make sure breaks and limits are consistent
    main = paste0(sp, '\nMean: ', round(m, 2), " | SD: ", round(s, 2))
  ) #add species, and summary stats to main
}
dev.off()

#individual pngs

for (x in 1:nrow(speciesMC)) {
  #pull data from mean/sd scores data.frame
  m <- speciesMC[x, 'meanConfidence']
  s <- speciesMC[x, 'sdConfidence']
  sp <- speciesMC[x, 'Species']

  sp <- gsub('/', '', sp)

  #use species.data.list to subset since that's already done and the list is in the same order as the summary stats spreadsheet
  spDF <- species.data.list[[x]]

  png(
    file = here::here(
      'SDMs/ConfidenceScores/Preliminary/histograms',
      paste0(sp, '.png')
    ),
    height = 6,
    width = 6,
    units = 'in',
    res = 300
  )
  #plot histogram
  hist(
    spDF$Score,
    xlim = c(0, 3),
    breaks = seq(0, 3, by = 1),
    ylim = c(0, 5),
    xlab = '', #make sure breaks and limits are consistent
    main = paste0(sp, '\nMean: ', round(m, 2), " | SD: ", round(s, 2))
  ) #add species, and summary stats to main
  dev.off()
}


##FINAL
###all submitted csvs should be added to the SDMs/ConfidenceScores/Final folder
### make sure to grab only the third tab in the csv - the other two are just instructions; the third one is the only one with data

#create combined data.frame
flist <- dir(
  here::here('SDMs/ConfidenceScores/Final/submitted_csvs'),
  pattern = 'NECVA2.0_Model_Confidence',
  full.names = T
)

template <- read.csv(
  here::here('SDMs/ConfidenceScores/Final/submitted_csvs/TEMPLATE.csv'),
  skip = 2
)
template <- template[, 1:3]

modConf <- NULL
for (x in 1:length(flist)) {
  #load in data frame & clean
  f <- read.csv(flist[x], skip = 2) #remove header when loading in
  f <- f[, 1:3] #remove key in later columns
  #add scorer column in case you want that information
  fname <- gsub('.csv', '', flist[x])
  f$Scorer <- paste(
    strsplit(fname, "_")[[1]][4],
    strsplit(fname, "_")[[1]][5],
    sep = '.'
  )

  ft <- merge(template, f, by = 'Species', all.x = T)

  #append to data.frame
  modConf <- rbind(modConf, ft)
  print(x)
}
#clean up
modConf <- modConf[, c('Species', 'Score.y', 'Scorer')]
colnames(modConf)[2] <- "Score"
modConf$Score <- replace(modConf$Score, modConf$Score == 'no model', NA)
modConf$Score <- as.numeric(modConf$Score)

write.csv(
  modConf,
  file = here::here('SDMs/ConfidenceScores/Final/raw_combined_scores.csv')
) #save for prosperity (the above should be quick but just in case)

#check for missing scores - all should be 5 if everyone participated (they didn't)
table(modConf$Species[-which(is.na(modConf$Score))])

#run model.confidence - similar to sensitivity score workflows with lapply
species.data.list <- split(modConf, modConf$Species)
species.conf <- lapply(species.data.list, calculate_model_confidence)
speciesMC <- do.call(rbind, species.conf)
speciesMC$Species <- rownames(speciesMC)
write.csv(
  speciesMC,
  file = here::here('SDMs/ConfidenceScores/Final/mean_sd_scores.csv')
)

#speciesMC <- speciesMC[-which(is.nan(speciesMC$meanConfidence)),]

#make histograms
pdf(
  file = here::here('SDMs/ConfidenceScores/Final/preliminary_histograms.pdf'),
  height = 11,
  width = 8
)
par(mfrow = c(3, 2))
for (x in 1:nrow(speciesMC)) {
  #pull data from mean/sd scores data.frame
  m <- speciesMC[x, 'meanConfidence']
  s <- speciesMC[x, 'sdConfidence']
  sp <- speciesMC[x, 'Species']

  #use species.data.list to subset since that's already done and the list is in the same order as the summary stats spreadsheet
  spDF <- species.data.list[[x]]

  #plot histogram
  hist(
    spDF$Score,
    xlim = c(0, 3),
    breaks = seq(0, 3, by = 0.5),
    ylim = c(0, 5),
    xlab = '', #make sure breaks and limits are consistent
    main = paste0(sp, '\nMean: ', round(m, 2), " | SD: ", round(s, 2))
  ) #add species, and summary stats to main
}
dev.off()

#individual pngs

for (x in 1:nrow(speciesMC)) {
  #pull data from mean/sd scores data.frame
  m <- speciesMC[x, 'meanConfidence']
  s <- speciesMC[x, 'sdConfidence']
  sp <- speciesMC[x, 'Species']

  sp <- gsub('/', '', sp)

  #use species.data.list to subset since that's already done and the list is in the same order as the summary stats spreadsheet
  spDF <- species.data.list[[x]]

  png(
    file = here::here(
      'SDMs/ConfidenceScores/Final/histograms',
      paste0(sp, '.png')
    ),
    height = 6,
    width = 6,
    units = 'in',
    res = 300
  )
  #plot histogram
  hist(
    spDF$Score,
    xlim = c(0, 3),
    breaks = seq(0, 3, by = 0.5),
    ylim = c(0, 5),
    xlab = '', #make sure breaks and limits are consistent
    main = paste0(sp, '\nMean: ', round(m, 2), " | SD: ", round(s, 2))
  ) #add species, and summary stats to main
  dev.off()
}

############################################
