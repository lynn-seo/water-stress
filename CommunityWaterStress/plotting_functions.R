library(ggplot2)

library(echarts4r)
library(htmlwidgets)


severity_plot = function(hf=NULL,forecasted_output = NULL){
  # hf = as.data.frame(all_data[paste0('hf_daily_ensemble_summary')])
  hf = as.data.frame(hf)
  # median(hf[nrow(hf),-1])
  hf_stress  = median(as.numeric(hf[nrow(hf), -1]), na.rm = TRUE)
  
  get_security_rating <- function(hf_stress,
                                  thresholds = c(
                                    p50 = 10,
                                    p75 = 20,
                                    p90 = 30,
                                    p95 = 40,
                                    p99 = 50
                                  )) {
    
    if (hf_stress > thresholds["p99"]) {
      severity <- (1.00 - 0.85) / 2 + 0.85
      security_rating <- "Catastrophic"
      
    } else if (hf_stress > thresholds["p95"]) {
      severity <- (0.85 - 0.68) / 2 + 0.68
      security_rating <- "Extreme"
      
    } else if (hf_stress > thresholds["p90"]) {
      severity <- (0.68 - 0.51) / 2 + 0.51
      security_rating <- "Severe"
      
    } else if (hf_stress > thresholds["p75"]) {
      severity <- (0.51 - 0.34) / 2 + 0.34
      security_rating <- "Very high"
      
    } else if (hf_stress > thresholds["p50"]) {
      severity <- (0.34 - 0.17) / 2 + 0.17
      security_rating <- "High"
      
    } else {
      severity <- 0.17 / 2
      security_rating <- "Low-moderate"
    }
    
    list(
      severity = severity,
      security_rating = security_rating
    )
  }
  
  # hf_df = as.data.frame(readRDS(paste0('0_Historical/0_StressMetrics/hf_daily_ensemble_summary.rds')   ))
  # colnames(hf_df)[1] = 'date'
  # # head(rep_df$date)
  # hf_df = data.frame(date = hf_df$date, 
  #                     median_stress = apply(hf_df[,-1], 1, median))
  # hf_df$date <- as.Date(hf_df$date, format = "%d-%m-%Y")
  # hf_df <- hf_df[hf_df$date >= as.Date("1970-07-01"), ]
  # 
  # thresholds = quantile(hf_df$median_stress, 
  #         prob = c(0.5, 0.75, 0.9, 0.95, 0.99))
  # value is % of household failure
  # thresholds = data.frame(p99 = 41, p95 = 30.77, 
  #                         p90 = 24.36, p75 = 14.1, p50 = 5)
  
  
  security_max_hf = get_security_rating(hf_stress)
  severity = security_max_hf$severity
  security_rating <<- security_max_hf$security_rating
  
  if (!is.null(forecasted_output)){
    hf_stress = last(forecasted_output[['hf']])
    # hf_stress_min = min(forecasted_output[['hf']])
    
    # testforecasted_output <<- forecasted_output
    security_max_hf = get_security_rating(hf_stress)
    severity = security_max_hf$severity
    security_rating <<- security_max_hf$security_rating
    # print('min_security_rating')
    # min_security_rating <<- security_min_hf$security_rating
  }  
  
  
  color.gradient <- function(x, colors=c("red","yellow","blue", 'violet', 'black'), colsteps= length(unique(x))) {
    return( colorRampPalette(colors) (colsteps) [ findInterval(x, seq(min(x),max(x), length.out=colsteps)) ] )
  }
  
  severity_colours = color.gradient(x = seq(6), colors = c('green', 'yellow', 'red'))
  
  colours = c('lightblue', severity_colours[1], severity_colours[2], severity_colours[3], severity_colours[5], 
              "#D32F2F")
  e <- e_charts() |>
    e_gauge(
      value = severity*100,
      min = 0,
      max = 100,
      splitNumber = 10,
      
      axisLine = list(
        lineStyle = list(
          width = 40,
          color = list(
            list(0.17, "#0D47A1"),  # Low-moderate
            list(0.34, colours[3]),  # High
            list(0.51, colours[4]),  # Very high
            list(0.68, '#FFB300'),  # Severe
            list(0.85, colours[5]),   # Extreme 
            list(1, '#D32F2F')   #  Critical
          )
        )
      ),
      
      axisLabel = list(
        show = FALSE
      ),
      
      splitLine = list(
        length = 18,
        lineStyle = list(width = 0)
      ),
      
      axisTick = list(
        length = 8, 
        show = FALSE
      ),
      
      detail = list(
        show = FALSE
      ), 
      
    )
  
  e$x$opts$graphic <- list(
    list(
      type = "text",
      left = "15%",
      top = "63%",
      style = list(
        text = "Low-moderate",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    ),
    list(
      type = "text",
      left = "23%",
      top = "34%",
      style =list(
        text = "High",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    ),
    list(
      type = "text",
      left = "39%",
      top = "8%",
      style = list(
        text = "Very high",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    ),
    list(
      type = "text",
      left = "56%",
      top = "8%",
      style = list(
        text = "Severe",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    ),
    list(
      type = "text",
      left = "75%",
      top = "34%",
      style = list(
        text = "Extreme",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    ),
    list(
      type = "text",
      left = "74%",
      top = "63%",
      style = list(
        text = "Catastrophic",
        fill = "black",
        fontSize = 15,
        fontWeight = "bold",
        textAlign = "center"
      )
    )
  )
  
  return(e  )
}


residual_mass = function(initial_output=NULL,
                         forecasted_output = NULL,
                         days_forecast = NULL,
                         temporal_resolution = "daily", 
                         return_data=FALSE, 
                         start_year = 1915){
  name_metric = 'vol'
  binded_output_vol = readRDS(paste0('0_Historical/0_StressMetrics/','vol','_alltimes.rds'))
  binded_output_hf = readRDS(paste0('0_Historical/0_StressMetrics/','hf','_alltimes.rds'))
  dates = binded_output_vol$date
  med_vol = apply(binded_output_vol[,-1], 1, median)
  med_hf = apply(binded_output_hf[,-1], 1, median)
  df <- tibble(
    Date = as.Date(dates),
    vol = med_vol, 
    hf = med_hf
  )
  
  
  monthly_rep <- df %>%
    mutate(Date = floor_date(Date, "month")) %>%
    group_by(Date) %>%
    summarise(
      vol = min(vol, na.rm = TRUE),
      hf  = max(hf, na.rm = TRUE),
      .groups = "drop"
    )
  
  monthly_rep$'residual_mass_rainfall' = monthly_rain$cumulative_deviation
  head(monthly_rep)
  monthly_long <- monthly_rep %>%
    pivot_longer(
      cols = c(vol, hf, residual_mass_rainfall),
      names_to = "Variable",
      values_to = "Value"
    )
  
  ggplot(monthly_long, aes(Date, Value, colour = Variable)) +
    geom_line(linewidth = 0.6) +
    facet_grid(Variable~., scales = 'free_y')+
    scale_x_date(
      date_breaks = "10 years",
      date_labels = "%Y"
    ) +
    labs(
      x = "Year",
      y = "Value",
      colour = NULL
    ) +
    theme_bw()
  
  
  
  
  # obs_hist2 = initial_obs[initial_obs$year >= 1915,]
  obs_hist2 = initial_obs[initial_obs$Date >= '1915-04-01',]
  head(obs_hist2)
  plot_scale <- 'Monthly'
  
  monthly_rain <- obs_hist2 %>%
    mutate(Date = floor_date(Date, "month")) %>%
    group_by(Date) %>%
    summarise(
      monthly_rain = sum(Rain_mm, na.rm = TRUE),
      .groups = "drop"
    )
  
  #cumulative deviation based on mean(monthly_rain$Rain_mm)
  monthly_rain$deviation = monthly_rain$monthly_rain - mean(monthly_rain$monthly_rain)
  monthly_rain <- monthly_rain %>%
    mutate(
      cumulative_deviation = cumsum(deviation)
    )
  
    ggplot(monthly_rain, aes(x = Date, y = cumulative_deviation)) +
    geom_hline(yintercept = 0, linetype = "dashed", colour = "grey50") +
    geom_line(linewidth = 0.6, colour = "steelblue") +
    geom_point(size = 0.6, colour = "steelblue") +
    scale_x_date(
      date_breaks = "10 years",
      date_labels = "%Y",
      expand = c(0, 0)
    ) +
    labs(
      x = "Year",
      y = "Cumulative deviation (mm)"
    ) +
    theme_bw()
  
  
  
}

# time_scale = 'Monthly'
plotting_rainfall = function(obs_hist = obs_hist, start_year = 1970, time_scale = 'Yearly'){
  
  obs_hist = obs_hist[obs_hist$year >= start_year,]
  
  plot_scale <- time_scale   # "Daily", "Monthly", "Yearly"
  
  plot_data <- switch(
    plot_scale,
    
    "Daily" = obs_hist %>%
      select(Date, Rain_mm),
    
    "Monthly" = obs_hist %>%
      mutate(
        Date = as.Date(Date),
        month = floor_date(Date, "month")
      ) %>%
      group_by(month) %>%
      summarise(
        Rain_mm = sum(Rain_mm, na.rm = TRUE),
        .groups = "drop"
      ),
    
    "Yearly" = obs_hist %>%
      mutate(
        Date = as.Date(Date),
        water_year = if_else(month(Date) >= 7,
                             year(Date),
                             year(Date) - 1L),
        water_year = as.Date(paste0(water_year, "-07-01"))
      ) %>%
      group_by(water_year) %>%
      summarise(
        Rain_mm = sum(Rain_mm, na.rm = TRUE),
        .groups = "drop"
      )
  )
  
  colnames(plot_data)[1] = 'Date'
  
  # pp1 = ggplot(plot_data, aes(x = Date, y = Rain_mm)) +
  #   geom_line(linewidth = 0.4, colour = palette_nawra[2]) +
  pp1 <- ggplot(plot_data, aes(x = Date, y = Rain_mm)) +
    geom_col(
      fill = palette_nawra[2],
      colour = palette_nawra[2],
      width = 0.8
    )+
    scale_x_date(
      date_breaks = "10 years",
      date_labels = "%Y",
      expand = c(0, 0)
    ) +
    
    labs(
      # title = "Historical daily rainfall",
      x = "Year",
      y = "Rainfall (mm)"
    ) +
    theme_nawra(base_size = 13)+
    theme(axis.text.x = element_text(angle = 90, vjust =0.3), axis.title = element_text(size = 17)  ,legend.position = "right")
  
  if (plot_scale == "Daily") {
    pp1 <- pp1 +
      scale_x_date(
        date_breaks = "3 years",
        date_labels = "%d-%m-%Y",
        expand = c(0, 0)
      )
  }
  
  if (plot_scale == "Monthly") {
    pp1 <- pp1 +
      scale_x_date(
        date_breaks = "3 years",
        date_labels = "%m-%Y",
        expand = c(0, 0)
      )
  }
  
  if (plot_scale == "Yearly") {
    pp1 <- pp1 +
      scale_x_date(
        date_breaks = "3 years",
        date_labels = "%Y",
        expand = c(0, 0)
      )
  }
  
  return(pp1)
}


plotting_forecasted = function(forecasted){
  stacked_forecasted = c()
  
  for (ith in seq(length(forecasted))){
    tdf = forecasted[[ith]][,c('Date', 'Rain_mm')]
    tdf$'imember' = ith
    stacked_forecasted = rbind(stacked_forecasted,tdf)
  } 
  
  date_range <- nrow(stacked_forecasted)
  
  breaks <- if (date_range <= 30) {
    "1 day"
  } else if (date_range <= 60) {
    "1 week"
  } else if (date_range <= 180) {
    "1 month"
  } else if (date_range <= 730) {
    "3 months"
  } else {
    "1 year"
  }
  
  
  
  ppt = ggplot(stacked_forecasted, aes(
    x = Date,
    y = Rain_mm,
    group = imember,
    colour = factor(imember)
  )) + facet_grid(imember~.)+
    # geom_line() +
    geom_col(with = 25) +
    scale_x_date(
      date_breaks = breaks,
      date_labels = "%Y-%m-%d"
    ) +
    # geom_point(size = 1) +
    labs(
      x = "Date",
      y = "Rainfall (mm)",
      colour = "Hypothetical future rainfall patterns"
    ) +    theme_nawra(base_size = 13) +
    theme(axis.text.x = element_text(angle = 90, vjust =0.3), axis.title = element_text(size = 17)  ,legend.position = "bottom")
  return(ppt)
}





# forecasted_output = forecasted_out
# days_forecast = 1200

cdf_plot = function(  initial_output=NULL,
                                    forecasted_output = NULL,
                                    days_forecast = NULL,
                                    name_metric = 'sf2',
                                    temporal_resolution = "monthly", 
                                    return_data=FALSE, 
                                    start_year = 1970, 
                      obs_hist,
                      date_to_highlight = as.Date('2020-02-07'),
                      daily_rep_df = all_data[[paste0(name_metric,'_daily_ensemble_summary')]], 
                      rep_df =  all_data[[paste0(name_metric,'_',temporal_resolution,'_ensemble_summary')]]
                      ){
  
  # temporal_resolution = 'daily'
  # temporal_resolution = 'monthly'
  # temporal_resolution = 'seasonal'
  # temporal_resolution = 'yearly'
  daily_rep_df = as.data.frame(daily_rep_df)
  new_df = as.data.frame(rep_df)
  
  colnames(daily_rep_df)[1] = 'date'
  colnames(new_df)[1]='date'
  
  # names(rep_df)
  #highlight days
  #when forecast mode
  if (!is.null(forecasted_output)){
    
    new_row <- data.frame(
      date = as.Date(last(obs_hist$Date)+days_forecast),
      t(forecasted_output[[name_metric]])
    )
    names(new_row) = names(new_df)[seq(ncol(new_row))]
    new_row = new_row[,seq(ncol(new_row))]
    date_to_highlight_formatted <- format(date_to_highlight, format = "%d-%m-%Y")
    today_formatted <- last(daily_rep_df$date)
    projected_date = format(as.Date(last(obs_hist$Date)+days_forecast), "%d-%m-%Y")
    # print(date_to_highlight_formatted)
    # tail(daily_rep_df$date)
    highlight_df = daily_rep_df[which(daily_rep_df$date %in% c(date_to_highlight_formatted, today_formatted, projected_date)),]  
    highlight_df = highlight_df[,seq(ncol(new_row))]
    #TODO-check
    highlight_df = rbind(highlight_df, new_row)
    # nrow(highlight_df)
  }else{
    
    date_to_highlight_formatted <- format(date_to_highlight, format = "%d-%m-%Y")
    today_formatted <- last(daily_rep_df$date)
    projected_date=''
    # print(date_to_highlight_formatted)
    highlight_df = daily_rep_df[which(daily_rep_df$date %in% c(date_to_highlight_formatted, today_formatted)),]  
    # nrow(highlight_df)
  }  
  
  
  # colnames(new_df)
  # testnew_df <<-new_df
  dates=new_df$date
  percentiles <- t(
    apply(
      new_df[,-1],
      1,
      quantile,
      probs = c(0.25, 0.50, 0.75),
      na.rm = TRUE
    )
  )
  
  new_df = cbind(dates, as.data.frame(percentiles))
  colnames(new_df)[1] ='date'
  
  
  
  if (name_metric == 'hf'){
    y_title = 'Max. rainwater system failure\n(% households)'
  }else if (name_metric == 'sf2'){
    y_title = 'Max. cumulative shortfall (ML)'
  }else if (name_metric == 'sf'){
    y_title = 'Max. daily shortfall (ML)'
  }  else if (name_metric == 'vol'){
    y_title = 'Min. storage volume (ML)'
  }
  
  cdf_df <- new_df %>%
    select(`25%`, `50%`, `75%`) %>%
    pivot_longer(
      everything(),
      names_to = "Percentile",
      values_to = "Value"
    )
  
  
  cdf_wide <- cdf_df %>%
    mutate(id = rep(seq_len(n()/3), each = 3)) %>%
    pivot_wider(
      id_cols = id,
      names_from = Percentile,
      values_from = Value
    )
  cdf_wide <- cdf_wide %>%
    arrange(`50%`) %>%
    mutate(
      Exceedance = 1 - (row_number() - 0.5) / n()
    )
  
  # names(date_to_highlight_stat)
  
  #1st row:reference date, 2nd row: today, 3rd row: projected date
  date_to_highlight_stat <- t(
    apply(
      highlight_df[,-1],
      1,
      quantile,
      probs = c(0.25, 0.50, 0.75),
      na.rm = TRUE
    )  )
  
  date_to_highlight_stat = as.data.frame(date_to_highlight_stat)
  if (nrow(date_to_highlight_stat)==2){
    date_to_highlight_stat$variable = c('Reference date', 'Today')  
    y_values_referece_date = c(date_to_highlight_stat$`25%`[1], date_to_highlight_stat$`50%`[1], date_to_highlight_stat$`75%`[1])
    y_values_today = c(date_to_highlight_stat$`25%`[2], date_to_highlight_stat$`50%`[2], date_to_highlight_stat$`75%`[2])
    
    idx <- sapply(c( y_values_referece_date[2],y_values_today[2]), function(y) {
      which.min(abs(cdf_wide$`50%` - y))
    })
    
    closest <- cdf_wide[idx, ]
    point_df <- data.frame(
      x = c( closest$Exceedance[1],closest$Exceedance[2]),
      y= c(y_values_referece_date[2], y_values_today[2] ), 
      # Percentile = c('25%', '50%', '75%'),
      reference_point = c('Reference value', 'Today')
    )
    
    point_error <- data.frame(
      x = c(closest$Exceedance[1],closest$Exceedance[2]),
      ymin = c( y_values_referece_date[1], y_values_today[1]),
      ymax = c(y_values_referece_date[3], y_values_today[3] ),
      reference_point = c('Reference value', 'Today')
    )
    
    point_df$reference_point <- factor(
      point_df$reference_point, c('Reference value', 'Today')    )
    
  }else{
    date_to_highlight_stat$variable = c('Reference date', 'Today', 'Projected date')  
    y_values_referece_date = c(date_to_highlight_stat$`25%`[1], date_to_highlight_stat$`50%`[1], date_to_highlight_stat$`75%`[1])
    y_values_today = c(date_to_highlight_stat$`25%`[2], date_to_highlight_stat$`50%`[2], date_to_highlight_stat$`75%`[2])
    y_values_projected_date = c(date_to_highlight_stat$`25%`[3], date_to_highlight_stat$`50%`[3], date_to_highlight_stat$`75%`[3])
    
    idx <- sapply(c(y_values_referece_date[2], y_values_today[2], y_values_projected_date[2]), function(y) {
      which.min(abs(cdf_wide$`50%` - y))
    })
    
    closest <- cdf_wide[idx, ]
    point_df <- data.frame(
      x = c( closest$Exceedance[1],closest$Exceedance[2],closest$Exceedance[3]),
      y= c(y_values_referece_date[2], y_values_today[2],y_values_projected_date[2] ), 
      # Percentile = c('25%', '50%', '75%'),
      reference_point = c('Reference value', 'Today', 'Projected date')
    )
    
    point_error <- data.frame(
      x = c( closest$Exceedance[1],closest$Exceedance[2],closest$Exceedance[3]),
      ymin = c( y_values_referece_date[1], y_values_today[1],y_values_projected_date[1] ),
      ymax = c(y_values_referece_date[3], y_values_today[3],y_values_projected_date[3] ),
      reference_point = c('Reference value', 'Today', 'Projected date')
    )
    
    point_df$reference_point <- factor(
      point_df$reference_point,    c('Reference value', 'Today','Projected date')    )
    
    
  }
  
  
  cdf_pp = ggplot(cdf_wide, aes(x = Exceedance)) +    geom_ribbon(      aes(        ymin = `25%`,        ymax = `75%`      ),
                                                                        alpha = 0.25,      fill = "steelblue"    ) +
    geom_line(      aes(y = `50%`),      linewidth = 1,      colour = "steelblue4"    )+
    geom_errorbar(      data = point_error,      aes(x = x, ymin = ymin, ymax = ymax, colour = reference_point),
                        width = 0.01,      linewidth = 0.7,   inherit.aes = FALSE    ) +
    geom_point(      data = point_df,      aes(x = x, y = y, colour = reference_point),      size = 2,      inherit.aes = FALSE    ) +
    geom_segment(
      data = point_df,
      aes(
        x = x,
        xend = x,
        y = 0,
        yend = y,
        colour = reference_point
      ),
      linewidth = 0.7,
      linetype = "dashed",
      inherit.aes = FALSE
    )+
    
    theme_nawra(base_size = 13) +    scale_colour_manual(values = c(colour_pallete$reference_date, colour_pallete$today,colour_pallete$projected_date ))+
    scale_x_continuous(      labels = scales::percent_format(scale = 100)    ) +
    labs(       y= y_title,      x = 'Exceedance probability (%)', colour = ""    ) +
    theme(axis.text.x = element_text(angle = 90, vjust =0.3), axis.title = element_text(size = 17)  ,legend.position = "right")
  
  
  
  if (return_data) {
    return(list(
      plot = cdf_pp,
      reference_date = as.character(date_to_highlight_formatted),
      today = as.character(today_formatted),
      projected_date =  projected_date  ,
      median_df = point_df,
      error_bar_df = point_error
    ))
  }
  
  return(cdf_pp)
}



line_graph_full_record = function(  initial_output=NULL,
                                    forecasted_output = NULL,
                                    days_forecast = NULL,
                                    # name_metric = 'hf',
                                    name_metric = 'vol',
                                    temporal_resolution = 'daily', 
                                    return_data=FALSE, 
                                    start_year = 2021, 
                                    date_to_highlight = as.Date('2020-02-07'), 
                                    daily_rep_df = all_data[[paste0(name_metric,'_daily_ensemble_summary')]], 
                                    rep_df =  all_data[[paste0(name_metric,'_',temporal_resolution,'_ensemble_summary')]]
                                    ){
  
  # testdate_to_highlight <<- date_to_highlight
  # temporal_resolution = 'daily'
  # temporal_resolution = 'monthly'
  # temporal_resolution = 'seasonal'
  # temporal_resolution = 'yearly'
  daily_rep_df = as.data.frame(daily_rep_df)
  rep_df = as.data.frame(rep_df)
  # daily_rep_df = as.data.frame(all_data[paste0(name_metric,'_daily_ensemble_summary')])
  # rep_df = as.data.frame(all_data[paste0(name_metric,'_',temporal_resolution,'_ensemble_summary')])
  colnames(rep_df)[1] = 'date'
  rep_df = data.frame(date = rep_df$date, median_stress = apply(rep_df[,-1], 1, median))

  if (temporal_resolution=='daily'){
    new_df <- rep_df %>%
      mutate(date = as.Date(date, format = "%d-%m-%Y")) %>%
      filter(date >= as.Date(paste0(start_year,"-07-01"))) %>%
      mutate(date = format(date, "%d-%m-%Y"))
    # head(new_df)
  }else if (temporal_resolution=='monthly'){
    new_df <- rep_df %>%
      mutate(date2 = as.Date(paste0("01-", date), format = "%d-%m-%Y")) %>%
      filter(date2 >= as.Date(paste0(start_year,"-07-01"))) %>%      select(-date2)
    
  }else if (temporal_resolution=='seasonal'){
    new_df <- rep_df %>%
      tidyr::separate(
        date,
        into = c("season", "year"),
        sep = "-",
        convert = TRUE
      ) %>%
      filter(
        year > start_year |
          (year == start_year & season %in% c("JJA", "SON"))
      ) %>%
      mutate(
        date = paste0(season, "-", year)
      ) %>%
      select(date, median_stress)
    
    dates <- new_df$date
    new_df <- new_df[, !(names(new_df) %in% c("season", "year", "season_year"))]
    new_df = new_df[,c(which(names(new_df)=='date'),which(names(new_df)=='median_stress'))]
    # colnames(new_df)
  }  else if (temporal_resolution=='yearly'){
    # new_df <- rep_df %>%
    #   mutate(date2 = as.Date(paste0("01-", date), format = "%d-%m-%Y")) %>%
    #   filter(date2 >= as.Date(paste0(start_year,"-07-01")))
    new_df <- rep_df %>%
      filter(date >= start_year)
  }
  
  colnames(new_df) = c('x_label', 'stress')
  stat_fun <- switch(
    name_metric,    hf  = max,    sf  = max,    sf2 = max,    vol = min)
  
  
  # highlighted_values = list(today = last(new_df$stress))
  #when forecast mode
  plot_df = new_df
  new_row =c()
  projected_date = ''
  if (!is.null(forecasted_output)){
    
    # days_forecast = length(forecasted_output$hf)
    new_row <- data.frame(
      # 
      date = format(as.Date(last(daily_rep_df[,1]), format = "%d-%m-%Y") + seq(days_forecast),"%d-%m-%Y"),
      
      NA
    )
    
    names(new_row) <-c("x_label", 'stress')
    new_row$'stress'[nrow(new_row)] = last(forecasted_output[[name_metric]])
    plot_df = rbind(new_df, new_row)
     # testplot_df <<- plot_df
     # plot_df=testplot_df
    projected_date =  as.character(last(plot_df$x_label),"%d-%m-%Y") 
    # binded_output = rbind(binded_output, new_row)
  }  
  # tail(plot_df)
  plot_df$x_label <- factor(
    plot_df$x_label,
    levels = plot_df$x_label
  )
  # plot_df$x_label
  if (name_metric == 'hf'){
    y_title = 'Max. rainwater system failure\n(% households)'
  }else if (name_metric == 'sf'){
    y_title = 'Max. daily shortfall (ML)'
  }else if (name_metric == 'sf2'){
    y_title = 'Max. cumulative shortfall (ML)'
  }else if (name_metric == 'vol'){
    y_title = 'Min. storage volume (ML)'
  }
  
  
  
  date_to_highlight_formatted <- as.Date(date_to_highlight, format = "%d-%m-%Y")
  today_formatted <- as.Date(last(daily_rep_df$date), format = "%d-%m-%Y")
  m <- as.integer(format(date_to_highlight_formatted, "%m"))
  y <- as.integer(format(date_to_highlight_formatted, "%Y"))
  m_today <- as.integer(format(today_formatted, "%m"))
  y_today <- as.integer(format(today_formatted, "%Y"))
  
  n_years <- length(unique(sub(".*-", "", as.character(new_df$x_label))))
  n_year_breaks = round(n_years/10,0)
  
  if(temporal_resolution=='daily'){
    reference_date_label <- (format(date_to_highlight_formatted, "%d-%m-%Y"))
    today_label <- (format(today_formatted, "%d-%m-%Y"))
    
    # highlight_label = date_to_highlight
    breaks <- levels(plot_df$x_label)[seq(1, nlevels(plot_df$x_label), by = n_year_breaks*365)]
    # Add the last label if it's not already included
    breaks <- unique(c(breaks <- breaks[-length(breaks)], tail(levels(plot_df$x_label), 1)))
  }else if(temporal_resolution=='seasonal'){
    reference_date_label <- dplyr::case_when(
      m %in% c(12)    ~ paste0("DJF-", y + 1L),
      m %in% c(1, 2)  ~ paste0("DJF-", y),
      m %in% 3:5      ~ paste0("MAM-", y),
      m %in% 6:8      ~ paste0("JJA-", y),
      TRUE            ~ paste0("SON-", y)
    )
    today_label <- dplyr::case_when(
      m_today %in% c(12)    ~ paste0("DJF-", y_today + 1L),
      m_today %in% c(1, 2)  ~ paste0("DJF-", y_today),
      m_today %in% 3:5      ~ paste0("MAM-", y_today),
      m_today %in% 6:8      ~ paste0("JJA-", y_today),
      TRUE            ~ paste0("SON-", y_today)
    )  
    breaks <- levels(plot_df$x_label)[seq(1, nlevels(plot_df$x_label), by = n_year_breaks*4)]
    # Add the last label if it's not already included
    breaks <- unique(c(breaks <- breaks[-length(breaks)], tail(levels(plot_df$x_label), 1)))
  }else if(temporal_resolution=='monthly'){
    reference_date_label <- (format(date_to_highlight_formatted, "%m-%Y"))
    today_label <- (format(today_formatted, "%m-%Y"))
    breaks <- levels(plot_df$x_label)[seq(1, nlevels(plot_df$x_label), by = n_year_breaks*12)]
    # Add the last label if it's not already included
    breaks <- unique(c(breaks <- breaks[-length(breaks)], tail(levels(plot_df$x_label), 1)))
  }else if(temporal_resolution=='yearly'){
    reference_date_label <- (format(date_to_highlight_formatted, "%Y"))
    today_label <- (format(today_formatted, "%Y"))
    breaks <- levels(plot_df$x_label)[seq(1, nlevels(plot_df$x_label), by = n_year_breaks)]
    # Add the last label if it's not already included
    breaks <- unique(c(breaks <- breaks[-length(breaks)], tail(levels(plot_df$x_label), 1)))
  }
  
  reference_date_df <- subset(plot_df, x_label %in% c(reference_date_label, today_label))
  # reference_date_df
  colnames(daily_rep_df)[1] = 'date'

  #reference date
  reference_date_df$stress[1] = median(as.numeric(daily_rep_df[daily_rep_df$date == format(date_to_highlight_formatted, "%d-%m-%Y")  ,-1]))
  #today
  reference_date_df$stress[2] = median(as.numeric(daily_rep_df[daily_rep_df$date == format(today_formatted, "%d-%m-%Y")  ,-1]))

  line_p = ggplot(plot_df, aes(x = x_label, y = stress, group = 1)) +
    geom_line(linewidth = 0.6, colour = palette_nawra[2]) +
    #reference date
    geom_point(      data = reference_date_df[1,],      colour = colour_pallete$reference_date,    size = 3    )+
    geom_hline(      yintercept = reference_date_df$stress[1],      colour = colour_pallete$reference_date,      linetype = "dashed",      linewidth = 0.5    )+
    #today value
    geom_point(      data = reference_date_df[2,],      colour = colour_pallete$today,      size = 3    )+
    geom_hline(      yintercept = reference_date_df$stress[2],      colour = colour_pallete$today,      linetype = "dashed",      linewidth = 0.5    )+
    #projected date
    
    # #today value
    # geom_point(      data = dplyr::slice_tail(plot_df, n = 1),      colour = colour_pallete$today,      size = 3    )+
    # geom_hline(      yintercept = dplyr::slice_tail(plot_df, n = 1)$'stress',      colour = colour_pallete$today,      linetype = "dashed",      linewidth = 0.5    )+
    scale_x_discrete(      breaks = breaks ) +
    labs(      title = "Norfolk Island's combined household water stress through time (median ensemble value)",      x = "",      y = y_title    ) +
    theme_nawra(base_size = 13) +
    theme(      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)    )
  
  if (!is.null(forecasted_output)){
    projected_df = dplyr::slice_tail(plot_df, n = 1)
    names(projected_df) <- names(reference_date_df)
    reference_date_df = rbind(reference_date_df, projected_df)
    line_p = line_p+geom_point(      data = dplyr::slice_tail(plot_df, n = 1),      colour = colour_pallete$projected_date,      size = 3    )  +
      geom_hline(      yintercept = dplyr::slice_tail(plot_df, n = 1)$'stress',      colour = colour_pallete$projected_date,      linetype = "dashed",      linewidth = 0.5    )
  }
  
  # date_to_highlight_ymd <- 
  
  
  # testdate_to_highlight_formatted <<- (date_to_highlight_formatted)
  # date_to_highlight_formatted = testdate_to_highlight_formatted
  if (return_data) {
    return(list(
      plot = line_p,
      data = plot_df, 
      # (format(date_to_highlight_formatted, "%d-%m-%Y"))
      reference_date = as.character(format(date_to_highlight_formatted,"%d-%m-%Y")),
      today = as.character(format(today_formatted,"%d-%m-%Y")),
      projected_date =  projected_date  ,
      reference_date_df = reference_date_df
    ))
  }
  

}

# days_forecast= 30

boxwhisker_every_year <- function(
    initial_output=NULL,
    forecasted_output = NULL,
    days_forecast = NULL,
    name_metric = 'sf2',
    # name_metric = 'vol',
    temporal_resolution = "daily", 
    return_data=FALSE, 
    start_year = 1915, 
    date_to_highlight = '1970-01-01', all_data
) {
  
  if (temporal_resolution=='daily'){
    binded_output = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_daily.rds'))
  } else if (temporal_resolution=='monthly'){
    binded_output = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_monthly.rds'))
  } else if (temporal_resolution=='seasonal'){
    binded_output = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_seasonal.rds')   )
  } else if (temporal_resolution=='yearly'){
    binded_output = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_yearly.rds')   )
  }
  
  # all_data$sf2_daily
  # binded_output = all_data[[paste0(name_metric,'_',temporal_resolution)]]
  
  alltimes = all_data[[paste0(name_metric,'_alltimes')]]
  # alltimes = readRDS(paste0('0_Historical/0_StressMetrics/',name_metric,'_alltimes.rds')   )
  # binded_output$date
  #when forecast mode
  if (!is.null(forecasted_output)){
    
    new_row <- data.frame(
      date = as.Date(last(binded_output$date)+days_forecast),
      t(forecasted_output[[name_metric]])
    )
    
    binded_output = binded_output[,c(seq(length(t(forecasted_output[[name_metric]]))+1) )]
    names(new_row) <- names(binded_output)
    binded_output = rbind(binded_output, new_row)
    }
  
  # tail(binded_output)
  
  binded_output <- binded_output %>%
    mutate(
      year       = as.integer(format(date, "%Y")),
      month      = as.integer(format(date, "%m")),
      water_year = year - (month < 4)
    )
#   
  binded_output = binded_output[binded_output$year >=start_year,]

  binded_output$x_label <- binded_output$date##!! confirm this to be calendar year from Cuan
  if (!is.null(forecasted_output)){
    # binded_output$x_label[length(binded_output$x_label)] = paste0('Forecast after ', days_forecast,' days')
    binded_output$x_label[length(binded_output$x_label)] = last(binded_output$date)
  }
  
  binded_output <- binded_output %>%
    relocate(year, month, water_year, x_label,.after = date)
  
  ith_target_date <- which(
    # binded_output$date == last(binded_output$date)
    alltimes$date == date_to_highlight
  )

  # target_date <- binded_output[ith_target_date, ]
  target_date <- alltimes$date[ith_target_date ]
  
  quants <- quantile(
    # target_date$waterStress,
    as.numeric(alltimes[ith_target_date,-1]),
    probs = c(0.25, 0.5, 0.75),
    na.rm = TRUE
  )

  colours <- color.gradient(
    seq(5),
    colors = c("red", "yellow")
  )
  
  # binded_output = binded_output[,c(1:300)]
  binded_output_long <- binded_output %>%
    pivot_longer(
      cols = starts_with("par"),
      names_to = "parameter",
      values_to = "waterStress"
    )
  # head(binded_output)
  
  if (name_metric == 'hf'){
    y_title = 'Max. rainwater system failure\n(% Households)'
  }else if (name_metric == 'sf'){
    y_title = 'Max. daily shortfall (ML)'
  }else if (name_metric == 'sf2'){
    y_title = 'Max. cumulative shortfall (ML)'
  }else if (name_metric == 'vol'){
    y_title = 'Min. storage volume (ML)'
  }
  
  # unique(binded_output_long$x_label)
  binded_output_long$x_label = as.character(binded_output_long$x_label)
  x_levels <- unique(binded_output_long$x_label)
  last_pos <- length(x_levels)
  
  pp_ws2 <- ggplot(    binded_output_long,    aes(      x = (x_label),      y = waterStress, group = x_label    )  ) +
    geom_rect(      inherit.aes = FALSE,     xmin = last_pos - 0.5,xmax = last_pos + 0.5,    ymin = -Inf,      ymax = Inf,      fill = "yellow",
      alpha = 0.5    ) +
    geom_boxplot(      outlier.shape = NA,      fill = "lightblue"   ) +    theme_nawra(base_size = 13) +
    # geom_hline(      yintercept = quants,      linewidth = 0.1    ) +
    geom_hline(      yintercept = quants[1],      linewidth = 0.1,      colour = "red"    ) +
    geom_hline(      yintercept = quants[2],      linewidth = 0.5,      colour = "red"    ) +
    geom_hline(      yintercept = quants[3],      linewidth = 0.1,      colour = "red"    ) +
    theme(      axis.text.x = element_text(        angle = 90,        vjust = 0.5,        hjust = 1,        size = 13      ), 
      axis.title = element_text(size = 17)    ) +
    # scale_x_date(date_labels = '%Y-%m-%d',   date_breaks = "1 year")+
    labs(      x = "Water year",      y = y_title    )
  
  # if (temporal_resolution=='yearly'){
  #   pp_ws2 = pp_ws2 + scale_x_date( date_labels = "%Y") 
  # }
  
  if (name_metric %in% c('hf', 'sf2', 'sf', 'vol')){
    pp_ws2 =pp_ws2+theme(axis.title.x.bottom = element_blank())
  }
  
  for(i in 1:(length(quants)-1)) {

    pp_ws2 <- pp_ws2 +
      annotate(
        "rect",
        xmin = -Inf,
        xmax = Inf,
        ymin = quants[i],
        ymax = quants[i + 1],
        fill = colours[i],
        alpha = 0.2
      )
  }

  if (return_data) {
    return(list(
      plot = pp_ws2,
      data = binded_output_long,
      quantiles = quants
    ))
  }
  
  return(pp_ws2)
}



color.gradient <- function(x, colors=c("red","yellow","blue", 'violet', 'black'), colsteps= length(unique(x))) {
  return( colorRampPalette(colors) (colsteps) [ findInterval(x, seq(min(x),max(x), length.out=colsteps)) ] )
}
