build_tank_spec <- function(Nsamp = 1000) {
  library(data.table)
  library(truncnorm)
  
  if(Sys.info()["sysname"]=="Linux"){
    tankProperties = read.csv("1_Inputs/Aggregated_rainwater_tank_data_V3_09052020.csv", as.is = T)  
  }else{
    tankProperties = read.csv("1_Inputs/Aggregated_rainwater_tank_data_V3_09052020.csv", as.is = T)  
    # tankProperties = read.csv("//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app/1_Inputs/Aggregated_rainwater_tank_data_V3_09052020.csv", as.is = T)  
  }
  
  
  
  tankProperties = tankProperties[-which(tankProperties$Storage..L. == 2275),]
  colnames(tankProperties)= c('Portion', 'Roof_area_m2', 'Storage_L', 'No_people')
  tankProperties = tankProperties[!is.na(tankProperties$Storage_L),] 
  #79 obs
  tankProperties1 = tankProperties[which(tankProperties$Storage_L != 0),]
  if(Sys.info()["sysname"]=="Linux"){
    wuse = read.csv("1_Inputs/water_use.csv", as.is = T)  
  }else{
    wuse = read.csv("1_Inputs/water_use.csv", as.is = T)  
    # wuse = read.csv("//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app/1_Inputs/water_use.csv", as.is = T)
  }
  
  # the rest obs of tank and roof to generate water use
  tankProperties3 = tankProperties[!(tankProperties$Portion %in% wuse$ID),]
  # 25 houses of obs with water use
  tankProperties2 = cbind(tankProperties[which(tankProperties$Portion %in% wuse$ID),], 
                          wuse$Household.water.use[       do.call(c, sapply(tankProperties$Portion, function(x) which(x == wuse$ID)))] )
  colnames(tankProperties2)[5] = 'wu_house'
  
  data1 = data.frame(storage = tankProperties2$Storage_L, 
                     wu_house = tankProperties2$wu_house)
  #remove outlier
  data1 = data1[-18,]
  cor(data1$storage, data1$wu_house)
  
  model1 <- lm(wu_house ~ storage, data=data1)
  pred_interval <- predict(model1, newdata=data.frame(storage = tankProperties3$'Storage_L'), interval="prediction",
                           level = 0.95)
  pred_interval = data.frame(pred_interval)
  
  std = (pred_interval$fit[1]-pred_interval$lwr[1])/1.96
  #model on the regression line
  tankProperties4 = tankProperties3
  set.seed(111)
  
  for (ii in seq(nrow(tankProperties4))){
    tankProperties4$wu_house[ii] = pred_interval[ii,1]
  }
  tankProperties2$'type' = 'observed'
  tankProperties4$'type' = 'fitted'
  new_spec2 = rbind(tankProperties2, tankProperties4)
  
  
  #Generate water use for 79 houses
  tankProperties3 = tankProperties1
  pred_interval3 <- predict(model1, newdata=data.frame(storage = tankProperties3$'Storage_L'), interval="prediction",
                            level = 0.95)
  pred_interval3 = data.frame(pred_interval3)
  std3 = (pred_interval3$fit[1]-pred_interval3$lwr[1])/1.96
  
  tankProperties3$'fitted' = pred_interval3$fit
  tankProperties3$type = 'modelled'
  
  #78houses
  tankProperties3 = cbind(tankProperties3, as.data.frame(matrix(0, ncol=Nsamp, nrow = nrow(tankProperties3))))
  for (ii in seq(nrow(tankProperties3))){
    #set lower limit of 200L house water use, truncated normal distribution
    tankProperties3[ii,7:(Nsamp+6)] = truncnorm::rtruncnorm(n = Nsamp, a = 200,  mean = tankProperties3$'fitted'[ii], sd = std3)
  }
  
  return(tankProperties3)
}

