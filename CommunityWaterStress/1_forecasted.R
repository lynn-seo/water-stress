# if(Sys.info()["sysname"]=="Linux"){
#   ndir = paste0('/datasets/work/lw-niwra/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app')  
# }else{
#   ndir = '//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
# }
# 
# setwd(ndir)


add_forecast_data = function(obs, ndays_add=180, basePercentile){
  
  # last date
  last_date <- max(obs$Date)
  # create new dates
  new_dates <- seq(last_date + 1, by = "day", length.out = ndays_add)
  # build new rows
  new_rows <- data.frame(
    Date = new_dates
  )
  # derive all other columns from Date
  new_rows$year        <- as.integer(format(new_rows$Date, "%Y"))
  new_rows$month       <- as.integer(format(new_rows$Date, "%m"))
  new_rows$day         <- as.integer(format(new_rows$Date, "%d"))
  new_rows$day_of_year <- as.integer(format(new_rows$Date, "%j"))
  new_rows$WD_year     <- as.integer(format(new_rows$Date, "%Y"))
  new_rows$WD_week     <- as.integer(format(new_rows$Date, "%V"))
  new_rows$WD_day      <- as.integer(format(new_rows$Date, "%u"))
  new_rows$month_day  <- format(new_rows$Date, "%m-%d")
  # rainfall (choose one option)
  new_rows$Rain_mm <- 0   # or NA, or simulated
  obs$month_day  <- format(obs$Date, "%m-%d")
  
  sum_rain_period <- function(df, start_md, end_md) {
    
    cross_year <- start_md > end_md
    
    df <- df %>%
      mutate(
        season_year = if (cross_year) {
          ifelse(month_day >= start_md, WD_year, WD_year - 1)
        } else {
          WD_year
        }
      )
    
    df %>%
      filter(
        if (cross_year) {
          month_day >= start_md | month_day <= end_md
        } else {
          month_day >= start_md & month_day <= end_md
        }
      ) %>%
      group_by(season_year) %>%
      summarise(total_rain = sum(Rain_mm, na.rm = TRUE), .groups = "drop")
  }
  
  #seasonal sum
  seaonsal_series = sum_rain_period(obs, start_md = first(new_rows$month_day), end_md = last(new_rows$month_day))
  #insert seasonal year in obs
  obs2 <- obs %>%
    mutate(
      season_year = ifelse(
        month_day >= first(new_rows$month_day),
        WD_year,
        WD_year - 1
      )
    )
  
  # print(seaonsal_series$total_rain)
  # basePercentile=90
  p_rain <- quantile(
    seaonsal_series$total_rain,
    probs = basePercentile/100,
    na.rm = TRUE
  )
  
  # 7 closest rows
  closest_7 <- seaonsal_series %>%
    mutate(
      distance = abs(total_rain - p_rain)
    ) %>%
    arrange(distance) %>%
    slice(1:7)
  # closest_7
  
  obs2 <- obs %>%
    mutate(
      season_year = ifelse(
        month_day >= first(new_rows$month_day),
        WD_year,
        WD_year - 1
      )
    )
  
  closest_7$total_rain[closest_7$total_rain == 0] <- 0.001

  closest_7$scaling_factor =  median(closest_7$total_rain)/closest_7$total_rain
  if (basePercentile==0){
    closest_7$scaling_factor = 0
  }
  selected_years <- closest_7$season_year
  # print(paste0('percentile = ',basePercentile))
  # print(selected_years)
  obs_selected <- obs2 %>%
    filter(season_year %in% selected_years)
  
  start_md <- first(new_rows$month_day)
  end_md   <- last(new_rows$month_day)
  
  obs_selected <- obs_selected %>%
    filter(
      if (start_md <= end_md) {
        month_day >= start_md & month_day <= end_md
      } else {
        month_day >= start_md | month_day <= end_md
      }
    )
  
  ensemble_inputs <- obs_selected %>%
    group_by(season_year) %>%
    group_split()
  ensemble_inputs = lapply(ensemble_inputs, as.data.frame)
  
  obs_with_projected_rainfall = list()
  for (ith in seq(length(ensemble_inputs))){
    new_rows$Rain_mm = ensemble_inputs[[ith]]$Rain_mm[seq(nrow(new_rows))] * closest_7$scaling_factor[ith] 
    new_rows <- new_rows[, names(obs)]  
    # append
    # obs_with_projected_rainfall[[ith]] <- rbind(obs, new_rows)
    obs_with_projected_rainfall[[ith]] <- new_rows
  }
  
  
  return(obs_with_projected_rainfall)
}



run_model = function(Nsamp = 100, forecasted_data){
  
  ith_runModel = function(ith_par = 1, forecasted_obs, last_row_results){
    params = select_parameter(ii=ith_par, Nsamp = Nsamp, iseed = 1001)
    test = algebraic_Rtank_function_v3(
      df = forecasted_obs,
      start_date = '2026-04-01',
      vol_last_hist = last_row_results$vol[ith_par,],
      sf2_last_hist = last_row_results$sf2[ith_par,],
      p = params$parameters,
      usage = params$water_demand,
      v_waterSaving = NULL
    )
    return(test)
  }
  
  last_row_results = list(sf2 = readRDS('0_Historical/lastRow_hist_output/sf2_lastDate_hist.rds'), 
                          vol = readRDS('0_Historical/lastRow_hist_output/vol_lastDate_hist.rds'))
  
  ncore <- parallel::detectCores() - 1
  cl <- makeCluster(ncore)
  
  registerDoParallel(cl)
  
  clusterEvalQ(cl, {
    source('CommunityWaterStress/global.R')
    source('CommunityWaterStress/generate_parameter_sets.R')
    source('CommunityWaterStress/build_tank_spec.R')
  })
  
  
  results <- foreach(
    ith = 1:Nsamp,
    .export = c(
      "ith_runModel",
      "forecasted_data",
      "last_row_results"
    )
  ) %dopar% {
    
    hf_list  <- vector("list", 7)
    sf_list <- vector("list", 7)
    sf2_list <- vector("list", 7)
    vol_list <- vector("list", 7)
    
    for (jth in 1:7) {
      
      run <- ith_runModel(
        ith_par = ith,
        forecasted_obs = forecasted_data[[jth]],
        last_row_results = last_row_results
      )
      
      hf_list[[jth]]  <- run$houses_fail
      sf_list[[jth]] <- run$shortfall
      sf2_list[[jth]] <- run$shortfall_csum2
      vol_list[[jth]] <- run$vol
      
    }
    
    list(
      hf  = hf_list,
      sf = sf_list,
      sf2 = sf2_list,
      vol = vol_list
    )
  }
  
  stopCluster(cl)

  
  output_forecasted <- list(
    hf  = lapply(results, `[[`, "hf"),
    vol = lapply(results, `[[`, "vol"),
    sf = lapply(results, `[[`, "sf"),
    sf2 = lapply(results, `[[`, "sf2")
  )
  
  merged_hf  = c()
  merged_sf = c()
  merged_sf2 = c()
  merged_vol = c()
  # ith_par =1
  # jth_forecast=1
  for (ith_par in seq(Nsamp)){
    temp_hf =c()
    temp_sf =c()
    temp_sf2 =c()
    temp_vol = c()
    #I took mean of 7 forecast members
    for (jth_forecast in seq(7)){
      #take last day(i.e. projected date) 's metric
      # temp_hf = c(temp_hf, max( output_forecasted$hf[[ith_par]][[jth_forecast]] )*100)
      # temp_vol = c(temp_vol, min( apply(output_forecasted$vol[[ith_par]][[jth_forecast]], 1, sum)   )/10^6*748/48)
      # temp_sf = c(temp_sf, max( apply(output_forecasted$sf[[ith_par]][[jth_forecast]], 1, sum)  )/10^6*748/48)
      # temp_sf2 = c(temp_sf2, max( apply(output_forecasted$sf2[[ith_par]][[jth_forecast]], 1, sum)  )/10^6*748/48)
      temp_hf = c(temp_hf, last( output_forecasted$hf[[ith_par]][[jth_forecast]]  )*100)
      temp_vol = c(temp_vol, last( apply(output_forecasted$vol[[ith_par]][[jth_forecast]], 1, sum)   )/10^6*748/48)
      temp_sf = c(temp_sf, last( apply(output_forecasted$sf[[ith_par]][[jth_forecast]], 1, sum)  )/10^6*748/48)
      temp_sf2 = c(temp_sf2, last( apply(output_forecasted$sf2[[ith_par]][[jth_forecast]], 1, sum)  )/10^6*748/48)
    }
    merged_hf= c(merged_hf, mean(temp_hf))
    merged_vol= c(merged_vol, mean(temp_vol))
    merged_sf= c(merged_sf, mean(temp_sf))
    merged_sf2= c(merged_sf2, mean(temp_sf2))
  
  }
  
  return(list (hf  = merged_hf, sf=merged_sf, sf2 =  merged_sf2,   vol = merged_vol))
}



##----###----example---this will be run on the app using forecased data
###2. generate future rainfall
# initial_obs = read_obs(nfil_rf_inpu = paste0('1_Inputs/rf_input_',Sys.Date(),'.csv'))
# initial_obs = read_obs(nfil_rf_inpu = paste0('1_Inputs/rf_input_','2026-09-06','.csv'))
# obs_hist <- initial_obs[  which(initial_obs$Date == '1915-04-01'):nrow(initial_obs),]
# forecasted <- add_forecast_data(  obs = obs_hist,  ndays_add = 120, basePercentile = 1)

# forecasted[[1]]


# forecasted_out = run_model(forecasted_data = forecasted, Nsamp = 200)
# forecasted_output = forecasted_out
# max(forecasted_out$hf)

# forecasted_out$hf

# summary stats of hf, sf2, vol have pulled out for the forecasted period 
# and need to paste this on stats from historical based model run 











  
  
  
  
  