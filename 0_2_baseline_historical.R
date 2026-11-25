library(rvest)
library(xml2)
library(data.table)

if(Sys.info()["sysname"]=="Linux"){
  ndir = paste0('/datasets/work/lw-niwra/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app')
  model_directory = '/datasets/work/lw-niwra/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
}else{
  model_directory = '//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
  ndir = '//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
}
setwd(ndir)

tdate = Sys.Date()
# tdate = '2026-09-13'


nfil_rf_input = paste0(ndir,'/1_Inputs/rf_input_',tdate,'.csv')

if (!file.exists(nfil_rf_input)){
  url <- "https://reg.bom.gov.au/jsp/ncc/cdio/weatherData/av?p_nccObsCode=136&p_display_type=dailyDataFile&p_startYear=&p_c=&p_stn_num=200288"
  
  page <- read_html(url)
  
  links <- html_elements(page, "a") |>
    html_attr("href")
  
  download_link <- links[
    grepl("dailyZippedDataFile", links)
  ]
  
  download_url <- paste0(
    "https://reg.bom.gov.au",
    download_link
  )
  
  destfile <- "IDCJAC0009_200288_1800.zip"
  
  download.file(
    download_url,
    destfile = destfile,
    mode = "wb",
    method = "libcurl",
    headers = c(
      "User-Agent" = "Mozilla/5.0",
      "Accept" = "*/*"
    )
  )
  
  
  unzip("IDCJAC0009_200288_1800.zip", exdir = "data")
  
  list.files("data")
  
  df <- read.csv(list.files("data", full.names = TRUE)[1])
  # colnames(df)
  ndf = df[,c(3,4,5,6,7,8)]
  # last(df)
  if (identical(as.character(tdate),   sprintf("%04d-%02d-%02d",
                                               last(ndf$Year),
                                               last(ndf$Month),
                                               last(ndf$Day))
  )
  ){
    
    write.csv(ndf, nfil_rf_input)  
    print(paste(nfil_rf_input,' is saved'))
  }
  
  # colnames(ndf) = c('year', 'month', 'day', 'Rain_mm')
  
}



# source('0_1_climate_loader.R')
source('CommunityWaterStress/community_model.R')
source('CommunityWaterStress/build_tank_spec.R')
source('CommunityWaterStress/generate_parameter_sets.R')
source('CommunityWaterStress/global.R')
# source('PlotTheme.R')
library(dplyr)
library(foreach)
library(doParallel)

# 0. read historical data
# tdate = Sys.Date()
# tdate = '2026-11-23'
initial_obs = read_obs(nfil_rf_inpu = file.path(model_directory,paste0('1_Inputs/rf_input_',tdate,'.csv')))
obs_hist <- initial_obs[  which(initial_obs$Date == '1915-04-01'):nrow(initial_obs),]
saveRDS(obs_hist , '0_Historical/0_StressMetrics/obs_hist.rds')
# 1. generate parameter sets
# nPars = 500
nPars = 200


# params = select_parameter(ii=1, Nsamp = 200, iseed = 1001)
# temp_out <-
#   algebraic_Rtank_function_v2(
#     # df = forecasted[[ii]],
#     df = obs_hist,
#     p = params$parameters,
#     usage = params$water_demand,
#     v_waterSaving = NULL
#   )
# 
# dim(temp_out$shortfall_csum2)
# 
# plot_df = data.frame(date = temp_out$Date, 
#            rain = temp_out$obs$Rain_mm,
#            hf = temp_out$houses_fail,
#            sf2 = apply(temp_out$shortfall_csum2, 1, mean))
# 
# 
# strow = which(temp_out$Date == '2019-01-01')
# endrow = which(temp_out$Date == '2021-01-01')
# plot_df = plot_df[strow:endrow,] 
# 
# head(plot_df$sf2)
# 
# library(dplyr)
# library(ggplot2)
# min(plot_df$sf2)
# max(plot_df$sf2)
# 
# plot_df_norm <- plot_df %>%
#   mutate(
#     rain_norm = (rain - min(rain, na.rm = TRUE)) /
#       (max(rain, na.rm = TRUE) - min(rain, na.rm = TRUE)),
#     sf2_norm = (sf2 - min(sf2, na.rm = TRUE)) /
#       (max(sf2, na.rm = TRUE) - min(sf2, na.rm = TRUE))
#   )
# 
# plot_df_norm
# 
# ggplot(plot_df_norm, aes(x = date)) +
#   geom_line(aes(y = rain_norm, colour = "Rain")) +
#   geom_point(aes(y = sf2_norm, colour = "SF2")) +
#   scale_colour_manual(
#     values = c("Rain" = "blue", "SF2" = "red")
#   ) + scale_x_date(date_breaks = "3 month", date_labels = "%Y-%m") +
#   labs(
#     x = NULL,
#     y = "Normalised value (0–1)",
#     colour = NULL
#   ) +  theme_bw()




# 2. run model
# ---- timing ----  and parallel
nfolder_pre = tdate
ncore <- parallel::detectCores() - 1
cl <- makeCluster(ncore)
registerDoParallel(cl)

######################################################################################################
# for (iseed in c(1001, 2001, 3001, 4001, 5001)) {
  for (iseed in c(1001)) {
# iseed = 1001
folderName = paste0(  "../0_prerun_ModelOutput/",nfolder_pre, "/seed",iseed)
dir.create(folderName, showWarnings = F, recursive = T)
print(folderName)

runtime <- system.time({

  foreach(
    jj = 1:nPars,
    .packages = c(),   # add package names if needed
    .export = c(
    #   "forecasted",
      "select_parameter",
      "algebraic_Rtank_function_v2",
    #   'rds_list',
      'folderName',
      'saveRDS'
    )
  ) %dopar% {


    params = select_parameter(ii=jj, Nsamp = nPars, iseed = iseed)

    dir.create(file.path(folderName,'capture'), recursive = T, showWarnings = F)
    dir.create(file.path(folderName,'houses_fail'), recursive = T, showWarnings = F)
    # dir.create(file.path(folderName,'obs'), recursive = T, showWarnings = F)
    dir.create(file.path(folderName,'sf'), recursive = T, showWarnings = F)
    dir.create(file.path(folderName,'sf2'), recursive = T, showWarnings = F)
    dir.create(file.path(folderName,'storage'), recursive = T, showWarnings = F)
    # for (ii in seq_along(forecasted)) {
     for (ii in 1) {
      temp_out <-
        algebraic_Rtank_function_v2(
          # df = forecasted[[ii]],
          df = obs_hist,
          p = params$parameters,
          usage = params$water_demand,
          v_waterSaving = NULL
        )

      fname = paste0('pars',jj)
      # saveRDS(temp_out$"initial_tank_capture",file.path(folderName,'capture',paste0(fname,'_capture.rds')))
      saveRDS(temp_out$"houses_fail",file.path(folderName,'houses_fail',paste0(fname,'_houses_fail.rds')))
      saveRDS(temp_out$'shortfall_csum2',file.path(folderName,'sf2',paste0(fname,'_sf2.rds')))
      saveRDS(temp_out$'vol',file.path(folderName,'storage',paste0(fname,'_storage.rds')))
      saveRDS(temp_out$'shortfall',file.path(folderName,'sf',paste0(fname,'_sf.rds')))

    }

  }

})
print(runtime)


}
stopCluster(cl)



#this is supposed to run everyday 
all_outputs = read_histroical_outputs(folderName = folderName, nPars = nPars)

# all_outputs$houses_fail$yearly

output_dir <- "0_Historical/0_StressMetrics"

metrics <- c("houses_fail" = "hf",
             "sf"          = "sf",
             "sf2"          = "sf2", 
             "storage"          = "vol"
             )

time_scales <- c("alltimes", "daily", "monthly", "seasonal", "yearly")

for (metric in names(metrics)) {
  prefix <- metrics[[metric]]
  
  for (time_scale in time_scales) {
    saveRDS(
      all_outputs[[metric]][[time_scale]],
      file.path(output_dir, sprintf("%s_%s.rds", prefix, time_scale))
    )
  }
}


################################################################################## pre-analysis for alltimes series 


write_ensemble_summary = function(name_metric, temporal_resolution = 'seasonal'){
  df = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_alltimes.rds')   )
  
  dates = df$date
  
  stat_fun <- switch(
    name_metric,    hf  = max,    sf  = max,    sf2 = max,    vol = min)
  
  rep_df <- switch(
    temporal_resolution,
    
    daily = df %>%
      mutate(date = format(date, "%d-%m-%Y")),
    
    monthly = df %>%
      mutate(date = lubridate::floor_date(date, "month")) %>%
      group_by(date) %>%
      summarise(
        across(everything(), ~ stat_fun(.x, na.rm = TRUE)),
        .groups = "drop"
      )   %>%
      mutate(date = format(date, "%m-%Y")) ,
    
    seasonal = df %>%
      mutate(
        date = as.Date(date),
        month = month(date),
        year = year(date),
        season = case_when(
          month %in% c(12, 1, 2)  ~ "DJF",
          month %in% c(3, 4, 5)   ~ "MAM",
          month %in% c(6, 7, 8)   ~ "JJA",
          TRUE                    ~ "SON"
        ),
        # Label DJF by the year of January/February
        season_year = if_else(month == 12, year + 1L, year),
        season_label = paste0(season, "-", season_year)
      ) %>%
      group_by(season_label) %>%
      summarise(
        # across(-c(date, month, year, season, season_year),
        across(-c(month, year, season, season_year),
               ~ stat_fun(.x, na.rm = TRUE)),
        .groups = "drop"
      ) %>%
      arrange(date) %>%
      dplyr::select(-date),
    
    yearly = df %>%
      mutate(
        water_year = if_else(
          month(date) >= 7,
          year(date) ,
          year(date) - 1L
        )
      ) %>%
      group_by(water_year) %>%
      summarise(
        across(where(is.numeric), ~ stat_fun(.x, na.rm = TRUE)),
        .groups = "drop"
      ),
    
    stop("Unknown temporal_resolution")
  )
  
  
  
  saveRDS(rep_df,file.path(output_dir,paste0(name_metric,'_',temporal_resolution,'_ensemble_summary.rds')))
  
}

write_ensemble_summary(name_metric = 'hf', temporal_resolution = 'daily')
write_ensemble_summary(name_metric = 'hf', temporal_resolution = 'monthly')
write_ensemble_summary(name_metric = 'hf', temporal_resolution = 'seasonal')
write_ensemble_summary(name_metric = 'hf', temporal_resolution = 'yearly')

write_ensemble_summary(name_metric = 'vol', temporal_resolution = 'daily')
write_ensemble_summary(name_metric = 'vol', temporal_resolution = 'monthly')
write_ensemble_summary(name_metric = 'vol', temporal_resolution = 'seasonal')
write_ensemble_summary(name_metric = 'vol', temporal_resolution = 'yearly')

write_ensemble_summary(name_metric = 'sf', temporal_resolution = 'daily')
write_ensemble_summary(name_metric = 'sf', temporal_resolution = 'monthly')
write_ensemble_summary(name_metric = 'sf', temporal_resolution = 'seasonal')
write_ensemble_summary(name_metric = 'sf', temporal_resolution = 'yearly')

write_ensemble_summary(name_metric = 'sf2', temporal_resolution = 'daily')
write_ensemble_summary(name_metric = 'sf2', temporal_resolution = 'monthly')
write_ensemble_summary(name_metric = 'sf2', temporal_resolution = 'seasonal')
write_ensemble_summary(name_metric = 'sf2', temporal_resolution = 'yearly')



##--------------------write lastDAte_hist.rds-------------------------
iseed <- 1001
folderName <- paste0(  "../0_prerun_ModelOutput/",  nfolder_pre,  "/seed", iseed)
files_sf2 <- list.files(  file.path(folderName, "sf2"),  full.names = TRUE)
out_sf2 <- do.call(  rbind,  lapply(files_sf2, function(f) {
  tdf <- readRDS(f)
  tdf[nrow(tdf), , drop = FALSE]
})
)
saveRDS(out_sf2,  '0_Historical/lastRow_hist_output/sf2_lastDate_hist.rds')


files_vol <- list.files(  file.path(folderName, "storage"),  full.names = TRUE)
# f = files_vol[1]
out_vol <- do.call(  rbind,  lapply(files_vol, function(f) {
  tdf <- readRDS(f)
  tdf[nrow(tdf), , drop = FALSE]
})
)
saveRDS(out_vol,  '0_Historical/lastRow_hist_output/vol_lastDate_hist.rds')


# last_sf2 = readRDS('0_Historical/lastRow_hist_output/sf2_lastDate_hist.rds') 
# dim(last_sf2)
# vol = readRDS('0_Historical/lastRow_hist_output/vol_lastDate_hist.rds')

# rsconnect::setAccountInfo(name='nawra-river', token='44602916AC126ED7FBA6D8A7CD8C117B', secret='cksvK97fSq3EkOP6cBRZMhoTSf4tfEivImj/e+5b')

# rsconnect::setAccountInfo(name='nawra-river', token='44602916AC126ED7FBA6D8A7CD8C117B', secret='cksvK97fSq3EkOP6cBRZMhoTSf4tfEivImj/e+5b')
##-------------------------deploy App---------------------------------------

rsconnect::accounts()

rsconnect::connectCloudClientCredentials(
  clientId="01a20b6c-71db-0a45-adcf-7a625b4d4719",
  clientSecret="VGDW+pQSuEoVbN3Bb/yxvBBgKNzeOMLjg3dqSUE1",
  account="nawra-river"
)


rsconnect::deployApp(account = "nawra-river",
                     server = "connect.posit.cloud",
                     appName = "water-stress", 
                     appVisibility = 'public')






