library(xts)
library(ggplot2)
library(reshape2)
# require(ncdf4)
require(dplyr)
require(doParallel)

read_obs = function(nfil_rf_inpu){
  # nfil_rf_inpu = '1_Inputs/rf_input_06052026.csv'
  #-- read rainfall ----------------------
  df     = Load_data(f= nfil_rf_inpu)
  # df     = read.csv(paste0("inputs/",Rainfall_data), as.is = TRUE)
  df$Rain_mm[is.na(df$Rain_mm)] = 0 # set all empty rainfall values to zero, 
  df$Date = as.Date(df$Date)
  # i.e. conservative estimate
  return(df)
}


# Load and Prepare Data
#========================

radioButtonsHTML <- function(inputId, label, choices, choicesLabels=NULL, selected = NULL, inline = FALSE, width = NULL){
  if(is.null(choicesLabels)){
    return(radioButtons(inputId, label, choices, selected, inline, width))
  }else{
    if(length(choicesLabels) != length(choices)){
      stop("")
    }else{
      rb <- radioButtons(inputId, label, choices, selected, inline, width)
      for(i in seq_along(choices)){
        rb$children[[2]]$children[[1]][[i]]$children[[1]]$children[[2]]$children[[1]] <- HTML(choicesLabels[i])
      }
      return(rb)
    }
  }
}


Load_netcdf = function(f){ 
    # Load realtime data from netcdf file
    nc      = data.frame(ncvar_get(nc_open(f), "precip"))
    return(nc) 
    }


Rain_mm = df

Faddcols = function(Rain_mm, startdate){ 
    # add additional columns to a dataframe
    df = data.frame(Rain_mm) 
    s           = seq(1,nrow(df))
    df$leadtime = s
    df$Date     = startdate + s
    df$Rain_mm          = as.numeric(df$Rain_mm)
    df$usage            = 0   # include usage data
    df$volneg           = 0       # set todays final volume
    df$vol              = 0       # set todays final volume
    df$shortfall        = 0       # set todays total shortfall
    df$roof_losses      = 0       # set roof losses
    df$flush_losses     = 0       # set flush losses
    df$overflow_losses  = 0       # set overflow losses
    df$detention_losses = 0       # set detention losses
    return(df)
    }



Haddcols = function(df){ 
    # add additional to a dataframe
    df$usage = 0              # include usage data
    df$volneg           = 0       # set todays final volume
    df$vol              = 0       # set todays final volume
    df$shortfall        = 0       # set todays total shortfall
    df$roof_losses      = 0       # set roof losses
    df$flush_losses     = 0       # set flush losses
    df$overflow_losses  = 0       # set overflow losses
    df$detention_losses = 0       # set detention losses
    return(df)
    }


Load_data = function(f){
    # Load historical data from csv file
    # Read Rainfall data
    # colnames(read.csv(f, header=TRUE))
    # test = read.csv(f, header=TRUE)[,c('Year','Month','Day','Rainfall.amount..millimetres.')]
    # colnames(test)
    df = read.csv(f, header=TRUE)[,c('Year','Month','Day','Rainfall.amount..millimetres.')]
    # df = read.csv(f, header=TRUE)
    colnames(df) = c('year','month','day','Rain_mm')
    # fill date from year, month and day
    df$Date   = paste(df$year, df$month, df$day,sep="-")
    # Get year month and day
    df$year	    = as.integer(df$year)
    df$month	= as.integer(df$month)
    df$day 	    = as.integer(df$day)
    # Get day of year
    df$day_of_year= as.integer(strftime(df$Date, format = "%j"))
    # Get ISO weekdate
    df$WD_year = as.integer(strftime(df$Date, format = "%G"))
    df$WD_week = as.integer(strftime(df$Date, format = "%V"))
    df$WD_day  = as.integer(strftime(df$Date, format = "%u"))
    # Get weekdate fortnight
    #df$WD_fortnight = as.integer(floor((df$WD_week/2) + 0.5))
    # Convert Date strings into R date format
    df$Date = as.Date(df$Date)
    return(df)
    }


Truncate_data = function(df,s,e){ 
    # Truncate data
    return(df[df$Date >= s & df$Date <= e,]) 
    }


Mark_leadtimes = function(df,startdate){
    # Mark leadtimes
	i               =  as.integer(format(startdate,"%j"))
	j               =  df$day_of_year - i
	a               =  ( (df$year %% 4) == 1 )
	df$leadperiod   =  ( as.integer(j>=0)*(df$year) ) + ( as.integer(j<0)*(df$year -1) )
	df$leadtime     =  ( as.integer(j>=0)*(j) ) + ( as.integer(j<0)*(j + 365 + as.integer(a)) ) + 1
	
	# No idea why Simon disccarded very first year and last year
	# discard the first and last leadperiods, which don't have a full set of lead times
	# df = df[!( (df$leadperiod == max(df$leadperiod)) | (df$leadperiod == min(df$leadperiod)) ),]
	return(df)
  }


usage_pattern = function(s_use, w_use, nppl){
  
  wu    = w_use * nppl
  su    = s_use * nppl
  #JAN to DEC  usage pattern
  u = c(rep(su,31+29), approx(c(1,31+30+31), c(su,wu), n = 31+30+31)$'y', rep(wu, 30+31+31), approx(c(1,30+31+30), c(wu,su), n = 30+31+30)$'y', rep(su,31))
  u = c(u,u)
  # values$'usage_design' = u[s:s+365]
  return(u)
  
}


# Raintank simulation
#---------------------------------------
Rtank_function = function(df, p, usage, v_waterSaving=NULL, waterSave_usage){
    
    df$Rain_mm[is.nan(df$Rain_mm)]  <- 0                                       
    
    rf = df$Rain_mm                                         # rainfall
    rf = df$Rain_mm - p$init_loss                           # initial loss of 1mm/day
    
    
    rf = sapply(rf, function(x) 
      if (x <0){
        x=0
        }else{
        x = x
        })
    
    v   = p$'roof_size'*rf                                    # water initially captured by roof
    rl  = v*(1-p$roof_eff) ;    v = v - rl                  # on roof losses
    fl  = pmin(v,p$flush_vol) ; v = pmax(v - p$flush_vol,0) # first flush losses

    df$initial_tank_capture = v
    df$roof_losses          = rl                            # set roof losses
    df$flush_losses         = fl                            # set flush losses

    df = as.list(df)
    n  = length(rf)
    
    df$vol[1] = p$'init_vol'*p$'ret_vol'*p$'eff_tank' #set initial volume = 

    
    # for(i in seq(2,n)){
    for(i in seq(1,n)){
      
        # v0 = df$vol[i-1]                 # yesterdays final volume
        if (i ==1){
        v0 = df$vol[i]                 # yesterdays final volume
        }else{
        v0 = df$vol[i-1]                 # yesterdays final volume
        }
      # u1 = df$usage[i]                 # todays usage
        t1 = df$initial_tank_capture[i]  # water captured initially today, before overflow/detention/usage etc

        v  = 0                # volume
        s  = 0                # shortfall 
        ol = 0                # overflow 
        dl = 0                # storm detention losses
        yie = 0
        # add todays runoff
        v = t1 + v0                                                       
        # # storm detention losses
        # if(v > p$det_vol){
        #   dl = p$det_vol
        #   v = v - dl
        # }              
        # spill before yield
        # tank overflow 
        if(v > p$ret_vol){
          ol = v - p$ret_vol
          v = p$ret_vol
        }            
        # subtract todays usage    
        # set u1 whether water saving measures triggered
        if (!is.null(v_waterSaving)){
          if (v <= v_waterSaving){
          u1 = waterSave_usage[as.integer(strftime(df$Date[i], format = "%j"))]    
            }else{
            u1 = usage[as.integer(strftime(df$Date[i], format = "%j"))]                 # todays usage        
            }
          }else{
          u1 = usage[as.integer(strftime(df$Date[i], format = "%j"))]                 # todays usage        
          }
        
        v = v - u1                                                        
        yie = u1  
        # record any shortfall of water
        if(v < 0){ 
          s = (-1)*v  
          yie = u1 - s   #yield
          v = 0 }                                    
        
        df$vol[i]                = v           # set todays final volume
        df$usage[i]              = u1     #set today water demand 
        df$yield[i]              = yie     # set todays  yield
        df$shortfall[i]          = s     # set todays total shortfall
        df$overflow_losses[i]    = ol    # set overflow losses
        df$detention_losses[i]   = dl    # set detention losses
        # df$initial_loss[i]   = il    # set initial loss
        if (i ==1){
          df$'shortfall_csum2'[i] = df$'shortfall'[i]
        }else{
          #shortfall 2 is the shortfall which resets when initial_tank_capture is positive  
          if (df$'initial_tank_capture'[i]>0){
            df$'shortfall_csum2'[i] = 0
          }else{
            df$'shortfall_csum2'[i]= df$'shortfall_csum2'[i-1] +df$'shortfall'[i]
          }  
        }
    }##  i

    # calculate total losses
  	df$total_losses = df$roof_losses +   
                        df$flush_losses + 
                        df$detention_losses 
  	                  # df$overflow_losses 
  	
    # calculate cumulative shortfall and losses
    df$'shortfall_csum'    = cumsum(df$shortfall)
    
    df$'virtualVol' = df$'vol' - df$'shortfall_csum2'
    
    
    df$'total_losses_csum' = cumsum(df$total_losses)
    df$'overflow_losses_csum' = cumsum(df$overflow_losses)
    df = data.frame(df)
    
    
  return(df)
}


Rtank_function_v2 <- function(
    df,
    p,
    usage,
    v_waterSaving = NULL,
    waterSave_usage = NULL
){
  
  # --------------------------------------------------
  # Input checks
  # --------------------------------------------------
  
  n <- nrow(df)
  
  rain <- df$Rain_mm
  rain[is.na(rain) | is.nan(rain)] <- 0
  
  # --------------------------------------------------
  # Rainfall after initial loss
  # --------------------------------------------------
  
  rf <- pmax(rain - p$init_loss, 0)
  
  # Roof capture
  capture <- p$roof_size * rf
  
  # Roof losses
  roof_losses <- capture * (1 - p$roof_eff)
  
  capture <- capture - roof_losses
  
  # First flush losses
  flush_losses <- pmin(capture, p$flush_vol)
  
  capture <- pmax(capture - flush_losses, 0)
  
  # --------------------------------------------------
  # Preallocate vectors
  # --------------------------------------------------
  
  vol                <- numeric(n)
  usage_out          <- numeric(n)
  yield_out          <- numeric(n)
  shortfall          <- numeric(n)
  overflow_losses    <- numeric(n)
  detention_losses   <- numeric(n)
  shortfall_csum2    <- numeric(n)
  
  # Initial tank volume
  vol[1] <- p$init_vol * p$ret_vol * p$eff_tank
  
  # Day of year lookup
  doy <- as.integer(format(df$Date, "%j"))
  
  # --------------------------------------------------
  # Main simulation loop
  # --------------------------------------------------
  
  for(ith in seq_len(n)){
    
    # Previous volume
    v0 <- if(ith == 1) vol[1] else vol[ith - 1]
    
    # Add captured runoff
    v <- v0 + capture[ith]
    
    # Overflow
    ol <- max(v - p$ret_vol, 0)
    
    if(v > p$ret_vol){
      v <- p$ret_vol
    }
    
    # Water demand
    if(!is.null(v_waterSaving) && v <= v_waterSaving){
      
      u1 <- waterSave_usage[doy[ith]]
      
    } else {
      
      u1 <- usage[doy[ith]]
      
    }
    
    # Subtract usage
    v <- v - u1
    
    # Yield and shortfall
    yie <- u1
    s <- 0
    
    if(v < 0){
      
      s <- -v
      yie <- u1 - s
      v <- 0
      
    }
    
    # Store outputs
    vol[ith]              <- v
    usage_out[ith]        <- u1
    yield_out[ith]        <- yie
    shortfall[ith]        <- s
    overflow_losses[ith]  <- ol
    
    # Consecutive shortfall tracker
    if(ith == 1){
      
      shortfall_csum2[ith] <- s
      
    } else {
      
      if(capture[ith] > 0){
        
        shortfall_csum2[ith] <- 0
        
      } else {
        
        shortfall_csum2[ith] <- shortfall_csum2[ith - 1] + s
        
      }
    }
  }
  
  # --------------------------------------------------
  # Final outputs
  # --------------------------------------------------
  
  total_losses <- roof_losses +
    flush_losses +
    detention_losses
  
  out <- data.frame(
    Date = df$Date,
    Rain_mm = rain,
    
    initial_tank_capture = capture,
    
    roof_losses = roof_losses,
    flush_losses = flush_losses,
    detention_losses = detention_losses,
    
    vol = vol,
    usage = usage_out,
    yield = yield_out,
    shortfall = shortfall,
    
    overflow_losses = overflow_losses,
    
    shortfall_csum = cumsum(shortfall),
    shortfall_csum2 = shortfall_csum2,
    
    virtualVol = vol - shortfall_csum2,
    
    total_losses = total_losses,
    total_losses_csum = cumsum(total_losses),
    
    overflow_losses_csum = cumsum(overflow_losses)
  )
  
  return(out)
}

Stepping = function(df,timestep, datasource){

    if (datasource == 3){
    
      df$leadstep = floor(df$'leadtime'/timestep)+df$'leadperiod'*1000      
      }else{
      df$leadstep = floor(df$leadtime/timestep)  
      }
    
    g   = group_by(df, leadstep)
    df = mutate(g, 						
            Rain_mm_ssum      = sum(Rain_mm),
            usage_ssum        = sum(usage),
            shortfall_ssum    = sum(shortfall)
            # ,
            # vol_ssum          = sum(vol),
            # virtualVol_ssum   = sum(virtualVol)
            )
    
    # extract final day in each timestep
    df = df[( (df$leadtime %% timestep) == (timestep-1) ),] 
    #df$leadtime = df$leadstep
    df = data.frame(df)
    
    
    return(df)
}



algebraic_Rtank_function = function(df, p, usage, v_waterSaving=NULL, waterSave_usage = NULL){
  
  df$Rain_mm[is.nan(df$Rain_mm)]  <- 0                                       
  
  rf = df$Rain_mm                                         # rainfall
  rf = df$Rain_mm - p$init_loss                           # initial loss 
  rf = sapply(rf, function(x) 
    if (x <0){
      x=0
    }else{
      x = x
    })
  
  v   = matrix(rf, ncol =1) %*% matrix(p$'roof_size', nrow = 1)                                      # water initially captured by roof
  rl  = v*(1-p$roof_eff) ;    v = v - rl                  # on roof losses

  p$'ret_vol' = p$'ret_vol'*p$'eff_tank'
  
  fl  = pmin(v, p$flush_vol)
  v = pmax(v - p$flush_vol,0) # first flush losses
  
  outdf = list()
  outdf$'Date' = df$'Date'
  outdf$'initial_tank_capture' = v
  outdf$'roof_losses'          = rl                            # set roof losses
  
  n  = length(rf)
  nid = ncol(v)
    
  #set initial volume = 
  outdf$vol = matrix(NaN, ncol= ncol(v), nrow = nrow(v))
  # outdf$vol[1,] = sapply(seq(length(p$'ret_vol')), function(x) min(p$'init_vol'*p$'ret_vol'[x], apply(v[1:180,],2,sum)[x])) 
  outdf$vol[1,] = p$'init_vol'*p$'ret_vol'
  
  outdf$usage = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$yield = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$shortfall = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$overflow_losses = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$days_fail  = rep(NaN, n)
  outdf$houses_fail  = rep(NaN, n)
  outdf$shortfall_csum2 = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  outdf$ppl_fail = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  
  # for(i in seq(2,n)){
  for(i in seq(1,n)){
    
    # v0 = df$vol[i-1]                 # yesterdays final volume
    if (i ==1){
      v0 = outdf$vol[i,]                 # yesterdays final volume
    }else{
      v0 = outdf$vol[i-1,]                 # yesterdays final volume
    }
    # u1 = df$usage[i]                 # todays usage
    t1 = outdf$'initial_tank_capture'[i,]  # water captured initially today, before overflow/detention/usage etc
    
    v  = rep(0, nid)                # volume
    s  = rep(0, nid)                # shortfall 
    ol = rep(0, nid)                # overflow 
    yie = rep(0, nid)
    # add todays runoff
    v = t1 + v0                                                       
    
    # tank overflow 
    for (jj in seq(nid)){
      if(v[jj] > p$ret_vol[jj]){
        ol[jj] = v[jj] - p$ret_vol[jj]
        v[jj] = p$ret_vol[jj]
      }                
    }
    # subtract todays usage    
    # set u1 whether water saving measures triggered
    if (!is.null(v_waterSaving)){
      if (v <= v_waterSaving){
        u1 = waterSave_usage[as.integer(strftime(outdf$Date[i], format = "%j")),]    
      }else{
        # todays usage        
        u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
      }
    }else{
      # todays usage        
      u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
    }
    
    
    
    v = v - u1                                                        
    yie = u1  
    # record any shortfall of water
    for (jj in seq(nid)){
    if(v[jj] < 0){ 
      s[jj] = (-1)*v[jj]  
      yie[jj] = u1[jj] - s[jj]   #yield
      v[jj] = 0 }            
    }
    
    outdf$'vol'[i,]                = v           # set todays final volume
    outdf$'usage'[i,]              = u1     #set today water demand 
    outdf$'yield'[i,]              = yie     # set todays  yield
    outdf$'shortfall'[i,]          = s     # set todays total shortfall
    outdf$'overflow_losses'[i,]    = ol    # set overflow losses
    
   outdf$'houses_fail'[i]         = length(which(v == 0))/length(v)
    
    outdf$'ppl_fail'[i,]            = sapply(v, function(x) if (x > 0){
      0 
    }else{
      1
    } )
      
    #total days that fail across all the properties
    outdf$'days_fail'[i]           = length(which(v == 0))
    
      if (i ==1){
        outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
        }else{
          
        # for (jj in seq(nid)){
        #shortfall 2 is the shortfall which resets when initial_tank_capture is positive
          if (outdf$'initial_tank_capture'[i,1]>0){
            outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
            }else{
            outdf$'shortfall_csum2'[i,]= outdf$'shortfall_csum2'[i-1,] + outdf$'shortfall'[i,]
            }
        }    
      # }
  
    
  }##  i
  
  # calculate total losses
  outdf$total_losses = outdf$roof_losses +  outdf$flush_losses 
  # outdf$overflow_losses 
  
  
  # calculate cumulative shortfall and losses
  outdf$'shortfall_csum'    = apply(outdf$shortfall, 2, cumsum)
  
  # outdf$'virtualVol' = outdf$'vol' - outdf$'shortfall_csum2'
  
  outdf$'total_losses_csum' = cumsum(outdf$total_losses)
  outdf$'overflow_losses_csum' = cumsum(outdf$overflow_losses)
  outdf$'obs' = df[,c('Date','Rain_mm')]
  
  return(outdf)
}



algebraic_Rtank_function_v2 <- function(
    df,
    p,
    usage,
    v_waterSaving = NULL,
    waterSave_usage = NULL
){
  
  # --------------------------------------------------
  # Rainfall preprocessing
  # --------------------------------------------------
  
  rain <- df$Rain_mm
  rain[is.na(rain) | is.nan(rain)] <- 0
  
  rf <- pmax(rain - p$init_loss, 0)
  
  # --------------------------------------------------
  # Initial roof capture
  # --------------------------------------------------
  
  capture <- tcrossprod(rf, p$roof_size)
  
  roof_losses <- capture * (1 - p$roof_eff)
  
  capture <- capture - roof_losses
  
  # Effective tank volume
  ret_vol <- p$ret_vol * p$eff_tank
  
  # First flush losses
  flush_losses <- pmin(capture, p$flush_vol)
  
  capture <- pmax(capture - p$flush_vol, 0)
  # saveRDS(capture, file = "hist_capture.rds")
  # --------------------------------------------------
  # Dimensions
  # --------------------------------------------------
  
  n <- nrow(capture)
  nid <- ncol(capture)
  
  # --------------------------------------------------
  # Preallocate outputs
  # --------------------------------------------------
  
  vol                 <- matrix(0, n, nid)
  usage_out           <- matrix(0, n, nid)
  yield_out           <- matrix(0, n, nid)
  shortfall           <- matrix(0, n, nid)
  overflow_losses     <- matrix(0, n, nid)
  shortfall_csum2     <- matrix(0, n, nid)
  ppl_fail            <- matrix(0, n, nid)
  
  houses_fail <- numeric(n)
  days_fail   <- numeric(n)
  
  # Initial volume
  vol[1, ] <- p$init_vol * ret_vol
  
  # --------------------------------------------------
  # Day-of-year lookup
  # --------------------------------------------------
  
  doy <- as.integer(format(df$Date, "%j"))
  
  # --------------------------------------------------
  # Main simulation loop
  # --------------------------------------------------
  # ith = 1000
  # ith = 1001
  # for(ith in 1000){
  for(ith in seq_len(n)){
    
    # Previous volume
    v0 <- if(ith == 1) vol[1, ] else vol[ith - 1, ]
    
    # Add runoff
    v <- v0 + capture[ith, ]
    
    # Overflow
    ol <- pmax(v - ret_vol, 0)
    
    v <- pmin(v, ret_vol)
    
    # Usage selection
    if(!is.null(v_waterSaving)){
      
      ws_id <- v <= v_waterSaving
      
      u1 <- usage[doy[ith], ]
      
      if(any(ws_id)){
        
        u1[ws_id] <- waterSave_usage[doy[ith], ws_id]
        
      }
      
    } else {
      
      u1 <- usage[doy[ith], ]
      
    }
    
    # Subtract demand
    v <- v - u1
    
    # Shortfall
    s <- pmax(-v, 0)
    
    # Yield
    yie <- u1 - s
    
    # Final volume
    v <- pmax(v, 0)
    
    # Save outputs
    vol[ith, ]             <- v
    usage_out[ith, ]       <- u1
    yield_out[ith, ]       <- yie
    shortfall[ith, ]       <- s
    overflow_losses[ith, ] <- ol
    
    # Failure stats
    fail_id <- v == 0
    
    ppl_fail[ith, ] <- fail_id
    
    days_fail[ith]   <- sum(fail_id)
    
    # houses_fail[ith] <- mean(fail_id)
    houses_fail[ith] <- length(which(v == 0))/length(v)
    
    
    # Consecutive shortfall
    if(ith == 1){
      
      shortfall_csum2[ith, ] <- s
      
    } else {
      
      if(any(capture[ith, ] > 0)){
        
        shortfall_csum2[ith, ] <- s
        
      } else {
        
        shortfall_csum2[ith, ] <-
          shortfall_csum2[ith - 1, ] + s
        
      }
    }
  }
  
  # --------------------------------------------------
  # Post processing
  # --------------------------------------------------
  
  total_losses <- roof_losses + flush_losses
  
  outdf <- list(
    
    Date = df$Date,
    obs = df[, c("Date", "Rain_mm")],
    
    initial_tank_capture = capture,
    
    roof_losses = roof_losses,
    flush_losses = flush_losses,
    
    vol = vol,
    usage = usage_out,
    yield = yield_out,
    shortfall = shortfall,
    
    overflow_losses = overflow_losses,
    
    shortfall_csum = apply(shortfall, 2, cumsum),
    
    shortfall_csum2 = shortfall_csum2,
    
    total_losses = total_losses,
    
    total_losses_csum = apply(total_losses, 2, cumsum),
    
    overflow_losses_csum = apply(overflow_losses, 2, cumsum),
    
    ppl_fail = ppl_fail,
    
    days_fail = days_fail,
    
    houses_fail = houses_fail
  )
  
  return(outdf)
}


#algebraic_Rtank_function_v3 uses forecasted rainfall, and it runs after 31/03/2026, so it starts with the 1/04/2026 rainfall and initial tank volume on 1/04/2026, and it runs until the end of the data (currently 31/03/2027)
algebraic_Rtank_function_v3 <- function(
    # start_ith = 18294,#this is 2026-04-01
    start_date = '2026-04-01',#this is 2026-04-01
    vol_last_hist,
    sf2_last_hist,
    df,
    p,
    usage,
    v_waterSaving = NULL,
    waterSave_usage = NULL
){
  
  # --------------------------------------------------
  # Rainfall preprocessing
  # --------------------------------------------------
  
  rain <- df$Rain_mm
  rain[is.na(rain) | is.nan(rain)] <- 0
  
  rf <- pmax(rain - p$init_loss, 0)
  
  # --------------------------------------------------
  # Initial roof capture
  # --------------------------------------------------
  
  capture <- tcrossprod(rf, p$roof_size)
  
  roof_losses <- capture * (1 - p$roof_eff)
  
  capture <- capture - roof_losses
  
  # Effective tank volume
  ret_vol <- p$ret_vol * p$eff_tank
  
  # First flush losses
  flush_losses <- pmin(capture, p$flush_vol)
  
  capture <- pmax(capture - p$flush_vol, 0)
  
  
  # --------------------------------------------------
  # Dimensions
  # --------------------------------------------------
  
  n <- nrow(capture)
  nid <- ncol(capture)
  
  # --------------------------------------------------
  # Preallocate outputs
  # --------------------------------------------------

  vol                 <- matrix(0, n, nid)
  usage_out           <- matrix(0, n, nid)
  yield_out           <- matrix(0, n, nid)
  shortfall           <- matrix(0, n, nid)
  overflow_losses     <- matrix(0, n, nid)
  shortfall_csum2     <- matrix(0, n, nid)
  ppl_fail            <- matrix(0, n, nid)

  houses_fail <- numeric(n)
  days_fail   <- numeric(n)
  
  # Initial volume
  vol[1, ] <- p$init_vol * ret_vol
  
  # --------------------------------------------------
  # Day-of-year lookup
  # --------------------------------------------------
  
  doy <- as.integer(format(df$Date, "%j"))
  
  # --------------------------------------------------
  # Main simulation loop
  # --------------------------------------------------
  # ith = 1000
  # ith = 1001
  # for(ith in seq(18293)){
  
  for(ith in seq_len(n)){
  # start_ith = which(df$Date == as.Date(start_date))
  # for (ith in start_ith:n){
    
    # Previous volume
    # v0 <- if(ith == 1) vol[1, ] else vol[ith - 1, ]
    # Previous volume, this read the last date from historical output
    v0 <- if(ith == 1) vol_last_hist else vol[ith - 1, ]
    
    # Add runoff
    v <- v0 + capture[ith, ]
    
    # Overflow
    ol <- pmax(v - ret_vol, 0)
    
    v <- pmin(v, ret_vol)
    
    # Usage selection
    if(!is.null(v_waterSaving)){
      
      ws_id <- v <= v_waterSaving
      
      u1 <- usage[doy[ith], ]
      
      if(any(ws_id)){
        
        u1[ws_id] <- waterSave_usage[doy[ith], ws_id]
        
      }
      
    } else {
      
      u1 <- usage[doy[ith], ]
      
    }
    
    # Subtract demand
    v <- v - u1
    
    # Shortfall
    s <- pmax(-v, 0)
    
    # Yield
    yie <- u1 - s
    
    # Final volume
    v <- pmax(v, 0)
    
    # Save outputs
    vol[ith, ]             <- v
    usage_out[ith, ]       <- u1
    yield_out[ith, ]       <- yie
    shortfall[ith, ]       <- s
    overflow_losses[ith, ] <- ol
    
    # Failure stats
    fail_id <- v == 0
    
    ppl_fail[ith, ] <- fail_id
    
    days_fail[ith]   <- sum(fail_id)
    
    # houses_fail[ith] <- mean(fail_id)
    houses_fail[ith] <- length(which(v == 0))/length(v)

    
    # Consecutive shortfall
    if(ith == 1){
      
      # shortfall_csum2[ith, ] <- s
      shortfall_csum2[ith, ] <- sf2_last_hist
      
    } else {
      
      if(any(capture[ith, ] > 0)){
        
        shortfall_csum2[ith, ] <- s
        
      } else {
        
        shortfall_csum2[ith, ] <-
          shortfall_csum2[ith - 1, ] + s
        
      }
    }
  }
  
  # saveRDS(vol, paste0('vol_',ith,'.rds'))
  # saveRDS(usage_out, paste0('usage_out_',ith,'.rds'))
  # saveRDS(yield_out, paste0('yield_out_',ith,'.rds'))
  # saveRDS(shortfall, paste0('shortfall_',ith,'.rds'))
  # saveRDS(overflow_losses, paste0('overflow_losses','_',ith,'.rds'))
  # saveRDS(ppl_fail, paste0('ppl_fail','_',ith,'.rds'))
  # saveRDS(days_fail, paste0('days_fail','_',ith,'.rds'))
  # saveRDS(houses_fail, paste0('houses_fail','_',ith,'.rds'))
  # saveRDS(shortfall_csum2, paste0('shortfall_csum2','_',ith,'.rds'))
                  
  
  # --------------------------------------------------
  # Post processing
  # --------------------------------------------------
  
  total_losses <- roof_losses + flush_losses
  
  outdf <- list(
    
    Date = df$Date,
    obs = df[, c("Date", "Rain_mm")],
    
    initial_tank_capture = capture,
    
    roof_losses = roof_losses,
    flush_losses = flush_losses,
    
    vol = vol,
    usage = usage_out,
    yield = yield_out,
    shortfall = shortfall,
    
    overflow_losses = overflow_losses,
    
    shortfall_csum = apply(shortfall, 2, cumsum),
    
    shortfall_csum2 = shortfall_csum2,
    
    total_losses = total_losses,
    
    total_losses_csum = apply(total_losses, 2, cumsum),
    
    overflow_losses_csum = apply(overflow_losses, 2, cumsum),
    
    ppl_fail = ppl_fail,
    
    days_fail = days_fail,
    
    houses_fail = houses_fail
  )
  
  return(outdf)
}



community_education_rFunction = function(df, p, usage, v_waterSaving=NULL, waterSave_usage = NULL, rule){
  
  df$Rain_mm[is.nan(df$Rain_mm)]  <- 0                                       
  
  rf = df$Rain_mm                                         # rainfall
  rf = df$Rain_mm - p$init_loss                           # initial loss 
  rf = sapply(rf, function(x) 
    if (x <0){
      x=0
    }else{
      x = x
    })
  
  v   = matrix(rf, ncol =1) %*% matrix(p$'roof_size', nrow = 1)                                      # water initially captured by roof
  rl  = v*(1-p$roof_eff) ;    v = v - rl                  # on roof losses
  
  p$'ret_vol' = p$'ret_vol'*p$'eff_tank'
  
  fl  = pmin(v, p$flush_vol)
  v = pmax(v - p$flush_vol,0) # first flush losses
  
  outdf = list()
  outdf$'Date' = df$'Date'
  outdf$'initial_tank_capture' = v
  outdf$'roof_losses'          = rl                            # set roof losses
  
  n  = length(rf)
  nid = ncol(v)
  
  #set initial volume = 
  outdf$vol = matrix(NaN, ncol= ncol(v), nrow = nrow(v))
  # outdf$vol[1,] = sapply(seq(length(p$'ret_vol')), function(x) min(p$'init_vol'*p$'ret_vol'[x], apply(v[1:180,],2,sum)[x])) 
  outdf$vol[1,] = p$'init_vol'*p$'ret_vol'
  
  outdf$usage = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$yield = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$shortfall = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$overflow_losses = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$days_fail  = rep(NaN, n)
  outdf$houses_fail  = rep(NaN, n)
  outdf$shortfall_csum2 = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  outdf$ppl_fail = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  
  # for(i in seq(2,n)){
  for(i in seq(1,n)){
    
    # v0 = df$vol[i-1]                 # yesterdays final volume
    if (i ==1){
      v0 = outdf$vol[i,]                 # yesterdays final volume
    }else{
      v0 = outdf$vol[i-1,]                 # yesterdays final volume
    }
    # u1 = df$usage[i]                 # todays usage
    t1 = outdf$'initial_tank_capture'[i,]  # water captured initially today, before overflow/detention/usage etc
    
    v  = rep(0, nid)                # volume
    s  = rep(0, nid)                # shortfall 
    ol = rep(0, nid)                # overflow 
    yie = rep(0, nid)
    # add todays runoff
    v = t1 + v0                                                       
    
    # tank overflow 
    for (jj in seq(nid)){
      if(v[jj] > p$ret_vol[jj]){
        ol[jj] = v[jj] - p$ret_vol[jj]
        v[jj] = p$ret_vol[jj]
      }                
    }
    # subtract todays usage    
    # set u1 whether water saving measures triggered
    if (!is.null(v_waterSaving)){
      if (v <= v_waterSaving){
        u1 = waterSave_usage[as.integer(strftime(outdf$Date[i], format = "%j")),]    
      }else{
        # todays usage        
        u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
      }
    }else{
      # todays usage        
      u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
    }
    
    ruleTable = list('1st' = data.frame(threshold = c(0.25, 0.2, 0.15, 0.1), wuse = c(0.9, 0.85, 0.8, 0.75)), 
                '2nd' = data.frame(threshold = c(0.5, 0.4, 0.3, 0.2), wuse = c(0.9, 0.85, 0.8, 0.75)),
                '3rd' = data.frame(threshold = c(1, 0.4, 0.3, 0.2), wuse = c(0.75, 0.75, 0.75, 0.75)))
    aRule = ruleTable[[rule]]
    
    #hypothetical community education campaign peoples household water consumption reduces as follows
    for (jj in seq(length(v))){
      if (v[jj] < aRule$threshold[1] *p$ret_vol[jj] & v[jj] >= aRule$threshold[2] *p$ret_vol[jj]){
        u1[jj] = aRule$wuse[1] * u1[jj]  
      }else if(v[jj]<  aRule$threshold[2] *p$ret_vol[jj] & v[jj]>= aRule$threshold[3]*p$ret_vol[jj]){
        u1[jj] = aRule$wuse[2] * u1[jj]
      }else if(v[jj] < aRule$threshold[3] *p$ret_vol[jj] & v[jj] >= aRule$threshold[4]*p$ret_vol[jj]){
        u1[jj] = aRule$wuse[3] * u1[jj]  
      }else if(v[jj] < aRule$threshold[4] *p$ret_vol[jj]){
        u1[jj] = aRule$wuse[4] * u1[jj]  
      }
    }
    
    v = v - u1                                                        
    yie = u1  
    # record any shortfall of water
    for (jj in seq(nid)){
      if(v[jj] < 0){ 
        s[jj] = (-1)*v[jj]  
        yie[jj] = u1[jj] - s[jj]   #yield
        v[jj] = 0 }            
    }
    
    outdf$'vol'[i,]                = v           # set todays final volume
    outdf$'usage'[i,]              = u1     #set today water demand 
    outdf$'yield'[i,]              = yie     # set todays  yield
    outdf$'shortfall'[i,]          = s     # set todays total shortfall
    outdf$'overflow_losses'[i,]    = ol    # set overflow losses
    
    outdf$'houses_fail'[i]         = length(which(v == 0))/length(v)
    
    outdf$'ppl_fail'[i,]            = sapply(v, function(x) if (x > 0){
      0 
    }else{
      1
    } )
    
    #total days that fail across all the properties
    outdf$'days_fail'[i]           = length(which(v == 0))
    
    if (i ==1){
      outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
    }else{
      
      # for (jj in seq(nid)){
      #shortfall 2 is the shortfall which resets when initial_tank_capture is positive
      if (outdf$'initial_tank_capture'[i,1]>0){
        outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
      }else{
        outdf$'shortfall_csum2'[i,]= outdf$'shortfall_csum2'[i-1,] + outdf$'shortfall'[i,]
      }
    }    
    # }
    
    
  }##  i
  
  # calculate total losses
  outdf$total_losses = outdf$roof_losses +  outdf$flush_losses 
  # outdf$overflow_losses 
  
  
  # calculate cumulative shortfall and losses
  outdf$'shortfall_csum'    = apply(outdf$shortfall, 2, cumsum)
  
  # outdf$'virtualVol' = outdf$'vol' - outdf$'shortfall_csum2'
  
  outdf$'total_losses_csum' = cumsum(outdf$total_losses)
  outdf$'overflow_losses_csum' = cumsum(outdf$overflow_losses)
  
  return(outdf)
}


waterTrade_rtank = function(df, p, usage, v_waterSaving=NULL, waterSave_usage = NULL){
  
  df$Rain_mm[is.nan(df$Rain_mm)]  <- 0                                       
  
  rf = df$Rain_mm                                         # rainfall
  rf = df$Rain_mm - p$init_loss                           # initial loss 
  rf = sapply(rf, function(x) 
    if (x <0){
      x=0
    }else{
      x = x
    })
  
  v   = matrix(rf, ncol =1) %*% matrix(p$'roof_size', nrow = 1)                                      # water initially captured by roof
  rl  = v*(1-p$roof_eff) ;    v = v - rl                  # on roof losses
  
  p$'ret_vol' = p$'ret_vol'*p$'eff_tank'
  
  fl  = pmin(v, p$flush_vol)
  v = pmax(v - p$flush_vol,0) # first flush losses
  
  outdf = list()
  outdf$'Date' = df$'Date'
  outdf$'initial_tank_capture' = v
  outdf$'roof_losses'          = rl                            # set roof losses
  
  n  = length(rf)
  nid = ncol(v)
  
  #set initial volume = 
  outdf$vol = matrix(NaN, ncol= ncol(v), nrow = nrow(v))
  # outdf$vol[1,] = sapply(seq(length(p$'ret_vol')), function(x) min(p$'init_vol'*p$'ret_vol'[x], apply(v[1:180,],2,sum)[x])) 
  outdf$vol[1,] = p$'init_vol'*p$'ret_vol'
  
  outdf$usage = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$yield = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$shortfall = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$overflow_losses = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       # set todays final volume
  outdf$days_fail  = rep(NaN, n)
  outdf$houses_fail  = rep(NaN, n)
  outdf$shortfall_csum2 = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  outdf$ppl_fail = matrix(NaN, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       

  outdf$'waterTraded' = matrix(0, ncol = ncol(outdf$vol), nrow = nrow(outdf$vol))       
  
  # for(i in seq(2,n)){
  for(i in seq(1,n)){
    
    # v0 = df$vol[i-1]                 # yesterdays final volume
    if (i ==1){
      v0 = outdf$vol[i,]                 # yesterdays final volume
    }else{
      v0 = outdf$vol[i-1,]                 # yesterdays final volume
    }
    # u1 = df$usage[i]                 # todays usage
    t1 = outdf$'initial_tank_capture'[i,]  # water captured initially today, before overflow/detention/usage etc
    
    v  = rep(0, nid)                # volume
    s  = rep(0, nid)                # shortfall 
    ol = rep(0, nid)                # overflow 
    yie = rep(0, nid)
    # add todays runoff
    v = t1 + v0                                                       
    
    # tank overflow 
    for (jj in seq(nid)){
      if(v[jj] > p$ret_vol[jj]){
        ol[jj] = v[jj] - p$ret_vol[jj]
        v[jj] = p$ret_vol[jj]
      }                
    }
        
    # set u1 whether water saving measures triggered
    if (!is.null(v_waterSaving)){
      if (v <= v_waterSaving){
        u1 = waterSave_usage[as.integer(strftime(outdf$Date[i], format = "%j")),]    
      }else{
        # todays usage        
        u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
      }
    }else{
      # todays usage        
      u1 = usage[as.integer(strftime(outdf$Date[i], format = "%j")),]
    }
    
    #water trade module
    vol = v
    demand = u1*3
    #houses that goes down to 3 days demand
    jjFail = which((demand/vol) >1)
  
    if (length(jjFail)>0){
      print(i)
      
      for (jj in jjFail ){
        jjSupply = order(vol/demand, decreasing = T)
        #update supplier which has the highest water stored
        if (c(vol/demand)[jjSupply[1]]>30){
          vol[jjSupply[1]] = vol[jjSupply[1]] - 4500
          vol[jj] = vol[jj] +4500
          
          outdf$'waterTraded'[i, jj] = 4500
          outdf$'waterTraded'[i, jjSupply[1]] =  outdf$'waterTraded'[i, jjSupply[1]] -4500  
        }
        
      }
    }
    #u
    #update volume after water trade
    v = vol
    
    v = v - u1                                                        
    yie = u1  
    # record any shortfall of water
    for (jj in seq(nid)){
      if(v[jj] < 0){ 
        s[jj] = (-1)*v[jj]  
        yie[jj] = u1[jj] - s[jj]   #yield
        v[jj] = 0 }            
    }
    
    outdf$'vol'[i,]                = v           # set todays final volume
    outdf$'usage'[i,]              = u1     #set today water demand 
    outdf$'yield'[i,]              = yie     # set todays  yield
    outdf$'shortfall'[i,]          = s     # set todays total shortfall
    outdf$'overflow_losses'[i,]    = ol    # set overflow losses
    
    outdf$'houses_fail'[i]         = length(which(v == 0))/length(v)
    
    outdf$'ppl_fail'[i,]            = sapply(v, function(x) if (x > 0){
      0 
    }else{
      1
    } )
    
    #total days that fail across all the properties
    outdf$'days_fail'[i]           = length(which(v == 0))
    
    if (i ==1){
      outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
    }else{
      
      # for (jj in seq(nid)){
      #shortfall 2 is the shortfall which resets when initial_tank_capture is positive
      if (outdf$'initial_tank_capture'[i,1]>0){
        outdf$'shortfall_csum2'[i,] = outdf$'shortfall'[i,]
      }else{
        outdf$'shortfall_csum2'[i,]= outdf$'shortfall_csum2'[i-1,] + outdf$'shortfall'[i,]
      }
    }    
  }##  i
  
  # calculate total losses
  outdf$total_losses = outdf$roof_losses +  outdf$flush_losses 
  # outdf$overflow_losses 
  
  
  # calculate cumulative shortfall and losses
  outdf$'shortfall_csum'    = apply(outdf$shortfall, 2, cumsum)
  
  # outdf$'virtualVol' = outdf$'vol' - outdf$'shortfall_csum2'
  
  outdf$'total_losses_csum' = cumsum(outdf$total_losses)
  outdf$'overflow_losses_csum' = cumsum(outdf$overflow_losses)
  
  colnames(outdf$'waterTraded') = paste0('h', seq(ncol(outdf$'waterTraded')))
  colnames(outdf$'vol') = paste0('h', seq(ncol(outdf$'vol')))
  
  return(outdf)
}



Stepping = function(df,timestep, datasource){
  
  if (datasource == 3){
    
    df$leadstep = floor(df$'leadtime'/timestep)+df$'leadperiod'*1000      
  }else{
    df$leadstep = floor(df$leadtime/timestep)  
  }
  
  g   = group_by(df, leadstep)
  df = mutate(g, 						
              Rain_mm_ssum      = sum(Rain_mm),
              usage_ssum        = sum(usage),
              shortfall_ssum    = sum(shortfall)
              # ,
              # vol_ssum          = sum(vol),
              # virtualVol_ssum   = sum(virtualVol)
  )
  
  # extract final day in each timestep
  df = df[( (df$leadtime %% timestep) == (timestep-1) ),] 
  #df$leadtime = df$leadstep
  df = data.frame(df)
  
  
  return(df)
}




optimiser_rfunction = function(obs, par, irun, paraSurvery = pars_survey, usage = waterDemand, scenario){
  
  #optimiser for cost analysis based on aggregated analysis
  load(paste0('../3_RData/RData_baseline/',scenario,'/run',irun,'.RData'))
  #calculate reliability for each household
  tdf = temp$vol
  fail_houses = apply(tdf, 2, function(x) 1-length(which(x==0))/nrow(tdf))
  
  
  #loop across all the houses that fail
  out = c()
  for (jj in which(fail_houses != 1)){
    
    print(date())
    print(jj)
    #select roof and water demand pattern for jjth house
    aTank = paraSurvery$ret_vol[jj]
    aRoof = paraSurvery$roof_size[jj]
    a_waterDemand = waterDemand[,jj]
    
    #optimise through  500 tank sizes
    n_samples = 500
    tanks = aTank*1.03^seq(n_samples)
    roofs = rep(aRoof, n_samples)
    wdemands = matrix(rep(a_waterDemand, n_samples), ncol = n_samples)
    par$ret_vol = tanks
    par$roof_size = roofs
    
    tout = algebraic_Rtank_function(df = obs, p = par, usage = wdemands)
    
    fail_houses2 = apply(tout$vol, 2, function(x) 1-length(which(x==0))/nrow(tout$vol))
    outdf = c()
    for (rel in c(1, 0.975, 0.95, 0.9, 0.85, 0.8)){
      outdf = rbind(outdf, 
                    data.frame(reliability = rel, 
                               tank = tanks[which.min(abs(fail_houses2-rel))]  )
      )}
    
    
    out = rbind(out, data.frame(id = jj, 
                                tank = aTank, roof = aRoof, demand = a_waterDemand[1], 
                                reliability = fail_houses[jj],
                                r1000 = outdf$tank[1], 
                                r975 = outdf$tank[2],
                                r950 = outdf$tank[3], 
                                r900 = outdf$tank[4], 
                                r850 = outdf$tank[5], 
                                r800 = outdf$tank[6] ))
  }
  
  return(out)
}



Stepping = function(df,timestep, datasource){
  
  if (datasource == 3){
    
    df$leadstep = floor(df$'leadtime'/timestep)+df$'leadperiod'*1000      
  }else{
    df$leadstep = floor(df$leadtime/timestep)  
  }
  
  g   = group_by(df, leadstep)
  df = mutate(g, 						
              Rain_mm_ssum      = sum(Rain_mm),
              usage_ssum        = sum(usage),
              shortfall_ssum    = sum(shortfall)
              # ,
              # vol_ssum          = sum(vol),
              # virtualVol_ssum   = sum(virtualVol)
  )
  
  # extract final day in each timestep
  df = df[( (df$leadtime %% timestep) == (timestep-1) ),] 
  #df$leadtime = df$leadstep
  df = data.frame(df)
  
  
  return(df)
}




Stepping_hostorical = function(df,timestep){
  
  df$leadstep = floor(df$'leadtime'/timestep)+df$'leadperiod'
  
  g   = group_by(df, leadstep)
  
  df = mutate(g, 						
              Rain_mm_ssum      = sum(Rain_mm),
              usage_ssum        = sum(usage),
              shortfall_ssum    = sum(shortfall)
              # ,
              # vol_ssum = sum(vol),
              # volneg_ssum = sum(virtualVol)
  )
  
  # extract final day in each timestep
  df = df[( (df$leadtime %% timestep) == (timestep-1) ),] 
  #df$leadtime = df$leadstep
  df = data.frame(df)
  return(df)
}


# Compute quantiles
#---------------------------------------
Compute_quantiles = function(df){

	# q = c(0,0.25,0.5,0.75,1)
	q = c(0,0.1,0.5,0.9,1)
	g  = group_by(df, leadtime)
    df = summarise(g,
                   virtualVol_ymin                    = quantile(virtualVol, q[1]),
                   virtualVol_lower                   = quantile(virtualVol, q[2]),
                   virtualVol_middle                  = quantile(virtualVol, q[3]),
                   virtualVol_upper                   = quantile(virtualVol, q[4]),
                   virtualVol_ymax                    = quantile(virtualVol, q[5]),
                   vol_ymin                       = quantile(vol, q[1]),
                   vol_lower                      = quantile(vol, q[2]),
                   vol_middle                     = quantile(vol, q[3]),
                   vol_upper                      = quantile(vol, q[4]),
                   vol_ymax                       = quantile(vol, q[5]),
                   shortfall_csum_ymin            = quantile(shortfall_csum, q[1]),
                   shortfall_csum_lower           = quantile(shortfall_csum, q[2]),
                   shortfall_csum_middle          = quantile(shortfall_csum, q[3]),
                   shortfall_csum_upper           = quantile(shortfall_csum, q[4]),
                   shortfall_cssum_ymax            = quantile(shortfall_csum, q[5]),
                   total_losses_csum_ymin       = quantile(total_losses_csum, q[1]),
                   total_losses_csum_lower      = quantile(total_losses_csum, q[2]),
                   total_losses_csum_middle     = quantile(total_losses_csum, q[3]),
                   total_losses_csum_upper      = quantile(total_losses_csum, q[4]),
                   overflow_losses_csum_ymax       = quantile(overflow_losses_csum, q[5]),
                   overflow_losses_csum_ymin       = quantile(overflow_losses_csum, q[1]),
                   overflow_losses_csum_lower      = quantile(overflow_losses_csum, q[2]),
                   overflow_losses_csum_middle     = quantile(overflow_losses_csum, q[3]),
                   overflow_losses_csum_upper      = quantile(overflow_losses_csum, q[4]),
                   overflow_losses_csum_ymax       = quantile(overflow_losses_csum, q[5]),
                   Rain_mm_ymin                = quantile(Rain_mm, q[1]),
                   Rain_mm_lower               = quantile(Rain_mm, q[2]),
                   Rain_mm_middle              = quantile(Rain_mm, q[3]),
                   Rain_mm_upper               = quantile(Rain_mm, q[4]),
                   Rain_mm_ymax                = quantile(Rain_mm, q[5]),
                   usage_ymin                = quantile(usage, q[1]),
                   usage_lower               = quantile(usage, q[2]),
                   usage_middle              = quantile(usage, q[3]),
                   usage_upper               = quantile(usage, q[4]),
                   usage_ymax                = quantile(usage, q[5]),
                   
                   )

  return(df)
}


# Construct plots
#---------------------------------------
boxfill1 	    = c("#41B6E6") # boxplot colours, one boxplot
boxfill2 	    = c("#41B6E6","#78BE20") # boxplot colours, two boxplots
linecolours1 	= c("#CC3E2A")  # line plot colours, one line
linecolours2 	= c("#CC3E2A", "#78BE20")  # line plot colours, two lines
linecolours3 	= c("#CC3E2A", "#00313C", "#78BE20")  # line plot colours, three lines

common_theme = theme(
		    strip.background   = element_blank(),
		    strip.text.y       = element_blank(),
		    axis.line.x        = element_line(colour="black", size=0.75, linetype=1),
		    axis.ticks.x       = element_line(colour="black", size=0.75, linetype=1),
		    axis.ticks.length  = unit(0.2, "cm"),
		    axis.line.y        = element_blank(),
		    axis.ticks.y       = element_blank(),
		    axis.title.y       = element_text(size=14, face = "plain"),
		    axis.title.x       = element_text(size=14, face = "plain"),
		    #axis.title.x       = element_blank(),
		    axis.text.x        = element_text(size=10, colour="black"),
		    axis.text.y        = element_text(size=10),
		    panel.grid.minor.x = element_blank(),
		    panel.grid.major.x = element_blank(),
		    panel.grid.minor.y = element_blank(),
		    panel.grid.major.y = element_line(colour="grey", size=0.5, linetype=1),
		    panel.background   = element_blank(),
		    plot.margin        = unit(c(0.1,0.1,0.1,0.1),"cm"),
		    legend.position    = "bottom",
		    legend.text        = element_text(size = 10, face = "plain"),
		    legend.title       = element_blank()
		    )



every_n_labeler = function(n = 3) {
  function (x) {
    ind = ((1:length(x)) - 1) %% n == 0
    x[!ind] = ""
    return(x)
  }
}


js <- '$("#radioSelection :input").each(function() {
    $(this).attr("id", "radio_" + $(this).val());
});'



radioTooltip <- function(id, choice, title, placement = "right", trigger = "hover", options = NULL){
  
  options = shinyBS:::buildTooltipOrPopoverOptionsList(title, placement, trigger, options)
  options = paste0("{'", paste(names(options), options, sep = "': '", collapse = "', '"), "'}")
  bsTag <- shiny::tags$script(shiny::HTML(paste0("
    $(document).ready(function() {
      setTimeout(function() {
        $('input', $('#", id, "')).each(function(){
          if(this.getAttribute('value') == '", choice, "') {
            opts = $.extend(", options, ", {html: true});
            $(this.parentElement).tooltip('destroy');
            $(this.parentElement).tooltip(opts);
          }
        })
      }, 500)
    });
  ")))
  htmltools::attachDependencies(bsTag, shinyBS:::shinyBSDep)
}


unfactorize <- function(df){
  for(i in which(sapply(df, class) == "factor")) df[[i]] = as.character(df[[i]])
  return(df)
}



Construct_plot = function(df,col,xaxis,yaxis,quant, datasource, zoom_range){
  
  x_lim=NULL
  
  if (is.null(df) | is.null(datasource)){
    pp = plot(NULL, xlim=c(0,1), ylim=c(0,1), ylab="y label", xlab="x lablel")
  }else{
    
    if (datasource == 3){  #design mode
     
     if (!(col %in% names(df))){
       df = df[[1]]
     }
  
     s = df[,c('Date',col)]
     
     
     dates = as.character(df$Date)
     dates = factor(dates, levels = dates)
     s$Date = dates
     s$Date = as.Date(s$Date, format = '%Y-%m-%d')
     colnames(s) = c('Date', 'value')
     
     if (!is.null(zoom_range$'xmin')){
       #TODO
       #design model plot is shifted to left for some reasone
       #temporarily I just applied 0.8 weight for the zoom_range
       
       rescaled_range = rescale(c(zoom_range$'xmin', zoom_range$'xmax'), from = c(0, 1), 
                                to = c(min(as.numeric(unique(s$Date))),max(as.numeric(unique(s$Date))))
                                )
       
       x_lim = as.Date(c(
                        s$'Date'[which.min( abs(as.numeric(s$Date) - min(rescaled_range)) )][1],
                        s$'Date'[which.min( abs(as.numeric(s$Date) - max(rescaled_range)) )][1]
                        ))
        }else{
          x_lim = NULL
        }
     
     
      pp =	ggplot(data=s) +  geom_line(aes(x= Date,y=value) )+  ylab(yaxis) +		xlab(xaxis) +
        scale_color_manual(values = linecolours1) +		common_theme +coord_cartesian(xlim=x_lim) +
        scale_x_date(labels = date_format('%d-%m-%Y'), breaks = trans_breaks(identity, identity, n = 8)) +
        scale_y_continuous(breaks = trans_breaks(identity, identity, n = 6))+
        theme(axis.title.y = element_text(color = "black"), axis.text.y  = element_text(color = "black"),
              axis.title.x = element_text(color = "black"), axis.text.x  = element_text(color = "black", angle=60, hjust=1),
              legend.position = "none", plot.margin = unit(c(0.1,0.1,1,0.1),"cm") ) 
      
    
    #projection and forecast mode   
    }else{
      # Melt and prepare dataframe
      dates = as.character(df$Date)
      dates = factor(dates, levels = dates)
      df$Date = dates
      df$Date = as.Date(df$Date, format = '%Y-%m-%d')

      if (!is.null(zoom_range$'xmin')){
        rescaled_range = rescale(c(zoom_range$'xmin', zoom_range$'xmax'), from = c(0,1), 
                                 to = c(min(as.numeric(unique(df$Date))),max(as.numeric(unique(df$Date)))))
        
        x_lim = as.Date(c(
          df$'Date'[ which.min(  abs(as.numeric(df$'Date') - min(rescaled_range)) ) ][1],
          df$'Date'[ which.min(  abs(as.numeric(df$'Date') - max(rescaled_range))  ) ][1]
        ))
      }else{
        x_lim = NULL
        
      }
      m = melt(df,id.vars="Date")
      
      m$chart    = colsplit(m$variable,"_(?!.*_)",c("chart","type"))$chart
      m$variable = colsplit(m$variable,"_(?!.*_)",c("chart","type"))$type
      # note that "_(?!.*_)" is a regular expression matching the last underscore
      
      s = as.data.frame(subset(m,(chart == col)))
   
      if (length(unique(m$Date)) > 150){
        n_label = 30
        }else if(length(unique(s$Date)) < 100 & length(unique(s$Date)) > 50){
        n_label = 10
        }else if(length(unique(s$Date)) < 50 & length(unique(s$Date)) > 20){
        n_label = 3
        }else{
        n_label = 1
        }
      
      pp =	ggplot(data=s) +  geom_boxplot(aes(x= (Date), y=value, group = Date), outlier.shape = NA) + common_theme +
            coord_cartesian(xlim = x_lim) +             ylab(yaxis) +		xlab(xaxis) +
            # scale_x_date(labels = date_format('%d-%m-%Y'), breaks = '1 month',date_breaks = '1 week', date_minor_breaks = '1 days') +
            scale_x_date(labels = date_format('%d-%m-%Y'), breaks = trans_breaks(identity, identity, n = 8)) +
            scale_y_continuous(breaks = trans_breaks(identity, identity, n = 6))+
            theme(axis.title.y = element_text(color = "black"), axis.text.y  = element_text(color = "black"),
                  axis.title.x = element_text(color = "black"), axis.text.x  = element_text(color = "black", angle=60, hjust=1),
                  legend.position = "none", plot.margin = unit(c(0.1,0.1,1,0.1),"cm") ) 
    
    }
  }
  
  return(pp)    
}






Page_plot = function(title,G1,G2,G3,G4,G5,G6){
                    plot = gridExtra::grid.arrange(G1,G2,G3,G4,G5,G6, nrow=6, ncol = 1, 
                                                   top = textGrob(title))
                    # # plot =  ggdraw() + 
                    #       draw_text(title, x = 0.05, y =0.97, hjust = 0, vjust= 0, size = 10) +
                    #       draw_plot(plot, 0,0,0.95,0.95)
	                return(plot)
}






































