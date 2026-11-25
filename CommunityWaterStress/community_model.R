


#output is a single model run among all ensemble members
#tthis is to collect model output
yearly_stat_v2 = function(output, obs = obs_hist, variable, target_date = NULL){

  library(lubridate)
  if (variable %in% c('vol','storage' )){
    representative_statistics = function(x){min(x)}
  }else if(variable %in% c('sf', 'sf2','houses_fail', 'hf')){
    representative_statistics = function(x){max(x)}
  }
  
  
  if (variable %in%  c("sf2", 'vol', 'storage', 'sf')) {
    output <- apply(output, 1, sum)
    output = output/10^6*748/48 #convert L to ML as community scale
  }else if(variable %in% c('hf', 'houses_fail')){
    output = output*100 #convert house failture to as %
  }

  
  # target date
  if (is.null(target_date)) {
    target_date <- last(obs$Date)
  }
  # extract month-day from target date
  target_md <- format(as.Date(target_date), "%m-%d")
  # pull rows with same month and day
  dates <- as.Date(obs$Date)
  df_date = data.frame(date = as.Date(obs$Date))
  #all the time steps
  daily_output = data.frame(date = dates,
                            waterStress = output)
  
  df_date <- df_date %>%
    mutate(
      year = as.integer(format(date, "%Y")),
      month = as.integer(format(date, "%m")),
      water_year = year - (month < 4)
    )
  
  df_date <- df_date %>%
    mutate(
      season = case_when(
        month %in% c(1, 2, 3)  ~ "Summer",
        month %in% c(4, 5, 6)   ~ "Autumn",
        month %in% c(7, 8, 9)   ~ "Winter",
        month %in% c(10, 11, 12) ~ "Spring"
      )
    )

  rows_days= list()
  selected_record = list()
  rows_days[['daily']] <- which(format(as.Date(obs$Date), "%m-%d") == target_md)
  
  # convert to day-of-year
  target_doy <- yday(target_date)
  date_doy   <- yday(dates)
  # keep dates within ±15 days
  rows_days[['monthly']] <- which(abs(date_doy - target_doy) <= 15)
  
  #season 
  target_season = df_date[df_date$date == target_date,'season']
  rows_days[['seasonal']] <- which(df_date$season == target_season)
   
  #year
  selected_record[['daily']] = data.frame(date = obs$Date[rows_days[['daily']]], 
                                          waterStress = (output[rows_days[['daily']]])      )
  ##monthly
  # write.csv(obs$Date[rows_days[['monthly']]], 'delete.csv')
  selected_record[['monthly']] = data.frame(date = obs$Date[rows_days[['monthly']]], 
                                          waterStress = output[rows_days[['monthly']]]      )
  
  selected_record[['monthly']] <- selected_record[['monthly']] %>%
    mutate(
      year = as.integer(format(date, "%Y")),
      month = as.integer(format(date, "%m")),
      label_year = year
    )
  
  selected_record[['monthly']] = selected_record[['monthly']] %>%
    group_by(label_year) %>%
    summarise(
      max_waterStress = representative_statistics(waterStress)
    )
  ##seasonal
  selected_record[['seasonal']] = data.frame(date = obs$Date[rows_days[['seasonal']]], 
                                            waterStress = output[rows_days[['seasonal']]]      )
  
  selected_record[['seasonal']] <- selected_record[['seasonal']] %>%
    mutate(      year = as.integer(format(date, "%Y")),
      month = as.integer(format(date, "%m")),
      label_year = year    )
  
  selected_record[['seasonal']] = selected_record[['seasonal']] %>%
                              group_by(label_year) %>%
                              summarise(max_waterStress = representative_statistics(waterStress )    )
  
  year_start = format(first(selected_record$daily$date), '%Y')
  selected_record$monthly = selected_record$monthly[selected_record$monthly$label_year>= year_start,]
  selected_record$seaonal = selected_record$seaonal[selected_record$seaonal$label_year>= year_start,]
  
  selected_record[['all_time_steps']]=daily_output
  yearly_daily_output = daily_output
  yearly_daily_output <- yearly_daily_output %>%
    mutate(
      year = as.integer(format(date, "%Y")),
      month = as.integer(format(date, "%m")),
      water_year = year - (month < 4)
    )
  
  yearly_stat <- yearly_daily_output %>%
    group_by(water_year) %>%
    summarise(
      max_waterStress = representative_statistics(waterStress),
      .groups = "drop"
    )
  
  colnames(yearly_stat) = c('date', 'waterStress')
  selected_record[['yearly']] = yearly_stat
  
  return(selected_record)
  
}



#this is supposed to run every day
read_histroical_outputs = function(folderName = '0_Historical/0_ModelOutput/20260617_165004/seed1001', nPars){

  variables <- c("houses_fail", "storage", "sf2", 'sf')
  
  ncore <- parallel::detectCores() - 1
  cl <- makeCluster(ncore)
  
  registerDoParallel(cl)
  
  all_results <- list()  #this is to plot historical output
  last_row_results = list()  #this is to continute to run the model from the last date in historical data
  # variable = 'sf'
  for (variable in variables) {
    # variable = 'houses_fail'
    variable_folderName <- file.path(folderName, variable)
    nfil <- list.files(variable_folderName)[1:nPars]
    
    all_results[[variable]] <- foreach(
      fil = nfil,
      .packages = c("dplyr"),
      .export = c(
        "yearly_stat_v2",
        "obs_hist",
        "variable"
      )
    ) %dopar% {
      # fil = nfil[1]
      rds_variable <- readRDS(
        file.path(variable_folderName, fil)
      )
      
      stats = yearly_stat_v2(
        output = rds_variable,
        obs = obs_hist,
        variable = variable,
        target_date = NULL
      )
    }
    
    
  }
  
  
  stopCluster(cl)
  
  
  
  all_outputs <- list()
  
  for (variable in variables) {
    
    # results_list already generated for this variable
    
    dates_to_present <- all_results$houses_fail[[1]][['daily']]$date
    
    alltimes <- data.frame(
      date = all_results$houses_fail[[1]]$all_time_steps$date
    )
    
    dail_df <- data.frame(date = dates_to_present)
    month_df <- data.frame(date = dates_to_present)
    seasonal_df <- data.frame(date = dates_to_present)
    yearly_df <- data.frame(date = dates_to_present)
    # ith = 1
    for (ith in seq_along(all_results$houses_fail)) {
      
      alltimes <- cbind(alltimes,
        all_results[[variable]][[ith]]$all_time_steps$waterStress
      )
      yearly_df <- cbind(yearly_df,
                         all_results[[variable]][[ith]]$yearly$waterStress
      )
      dail_df <- cbind(
        dail_df,
        all_results[[variable]][[ith]]$daily$waterStress
      )
      
      month_df <- cbind(
        month_df,
        all_results[[variable]][[ith]]$monthly$max_waterStress
      )
      
      seasonal_df <- cbind(
        seasonal_df,
        all_results[[variable]][[ith]]$seasonal$max_waterStress
      )
      
      colnames(alltimes)[ncol(alltimes)] <- paste0("par", ith)
      colnames(dail_df)[ncol(dail_df)] <- paste0("par", ith)
      colnames(month_df)[ncol(month_df)] <- paste0("par", ith)
      colnames(seasonal_df)[ncol(seasonal_df)] <- paste0("par", ith)
      colnames(yearly_df)[ncol(yearly_df)] <- paste0("par", ith)
    }
    
    all_outputs[[variable]] <- list(
      alltimes = alltimes,
      daily = dail_df,
      monthly = month_df,
      seasonal = seasonal_df, 
      yearly = yearly_df
    )
  }
  
 return(all_outputs)   
}
