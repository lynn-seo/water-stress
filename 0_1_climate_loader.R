library(rvest)
library(xml2)
library(data.table)

if(Sys.info()["sysname"]=="Linux"){
  ndir = paste0('/datasets/work/lw-niwra/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app')
}else{
  ndir = '//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
}
setwd(ndir)
tdate = Sys.Date()
# tdate = '2026-07-12'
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

