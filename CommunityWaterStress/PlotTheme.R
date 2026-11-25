color.gradient <- function(x, colors=c("red","yellow","blue", 'violet', 'black'), colsteps= length(unique(x))) {
  return( colorRampPalette(colors) (colsteps) [ findInterval(x, seq(min(x),max(x), length.out=colsteps)) ] )
}

remove_outliers <- function(x, na.rm = TRUE, ...) {
  qnt <- quantile(x, probs=c(.25, .75), na.rm = na.rm, ...)
  H <- 1.5 * IQR(x, na.rm = na.rm)
  y <- x
  y[x < (qnt[1] - H)] <- NA
  y[x > (qnt[2] + H)] <- NA
  y
}

load_ticks <- function(site_id, plot_id){
  test = read.csv('reference-CSVfiles/ticks_xy_table.csv', stringsAsFactors = FALSE, row.names =1)
  ticks_character = test[site_id,plot_id]
  
  xticks_character = strsplit(gsub('[()]','',strsplit(ticks_character,'/')[[1]][1]),',')
  if (xticks_character == 'NULL'){
    ticks_x =NULL
  }else{
    splitted_ticks_x = as.numeric(xticks_character[[1]])
    ticks_x = seq(splitted_ticks_x[1],splitted_ticks_x[2],splitted_ticks_x[3])  
    # if (length(ticks_x) != 6){
    #   print('check ticks_x to length out 6')
    # }
  }
  
  yticks_character = strsplit(gsub('[()]','',strsplit(ticks_character,'/')[[1]][2]),',')
  
  if (yticks_character == 'NULL'){
    ticks_y =NULL
  }else{
    splitted_ticks_y = as.numeric(yticks_character[[1]])
    ticks_y = seq(splitted_ticks_y[1],splitted_ticks_y[2],splitted_ticks_y[3])  
    # if (length(ticks_y) != 5){
    #   print('check ticks_y to length out 5')
    # }
  }
  
  tick_lv = list(x=ticks_x, y= ticks_y)
  return(tick_lv)
}



pick_LocationOfFile <- function(t_catchment, type_file){
  dfdf = read.csv('reference-csvFiles/Locations_inputFiles.csv')
  if ((type_file %in% unique(dfdf$'filetype'))==FALSE){
    return(print('check name of file type in Locations_inputFiles.csv'))
  }else{
    location= as.character(dfdf[which(dfdf$filetype==type_file),t_catchment])  
  }
  return(location)
}


converterS <- function(array1, array2){
  #adjust array1 to array2
  multiplier = (max(array2)-min(array2))/(max(array1)-min(array1))
  convertedArray1 = array1*multiplier
  adder = min(array2)-min(convertedArray1)
  convertedArray1 = convertedArray1+adder
  result = list(multi=multiplier, adder = adder, converted = convertedArray1)
  return(result)
}


findFSL <- function(t_catchment, site_id){
 siteIDS_height = read.csv(paste0(pick_LocationOfFile(t_catchment, type_file = 'Location_AWRA_R_Final'),'/',t_catchment,'_sites_AWRA_R_Final.csv ')  )
 ithRow = which(as.character(siteIDS_height$Site_ID)==site_id)
 # which(siteIDS_height$Site_ID==site_id)
 
 riverBed = siteIDS_height[ithRow,]$Revised_FSL-siteIDS_height[ithRow,]$FSL_height_above_bed
 revisedFSL = siteIDS_height[ithRow,]$Revised_FSL
return(result=list(riverBed=riverBed, revisedFSL=revisedFSL))
}


ticks = function (data_array, nInterval=5, na.rm = TRUE, scale_factor=-1){
  if (scale_factor==-1){
    mini = round(min(data_array, na.rm = na.rm), scale_factor)
    maxi = round(max(data_array, na.rm = na.rm), scale_factor)
    maxi = ceiling(max(data_array, na.rm = na.rm)/10)*10
  }else{
    mini = round(min(data_array, na.rm = na.rm), scale_factor)
    maxi = round(max(data_array, na.rm = na.rm), scale_factor)    
  }
  intervals = round((maxi - mini)/(nInterval), scale_factor)  
  while (intervals==0){
    scale_factor=scale_factor+1
    mini = round(min(data_array, na.rm = na.rm), scale_factor)
    maxi = round(max(data_array, na.rm = na.rm), scale_factor)
    intervals = round((maxi - mini)/(nInterval), scale_factor)  
  }
  
  #gap between mini and maxi
  bound_size = intervals * nInterval
  #seq of each segments
  ticks = seq(mini, by=intervals, length.out = nInterval+1)
  min_max = c(first(ticks), last(ticks))
  result = list(intervals = intervals, ticks = ticks , bound_size= bound_size, limits=min_max)
  return (result)
}


#ggplot theme for NAWRA project
theme_nawra <- function(base_size=8, base_family='Calibri') {
  library(ggthemes);  library(extrafont);  loadfonts(quiet = T);  fonts()
  # windowsFonts(Calibri=windowsFont("Calibri"))
  (theme_foundation(base_size=base_size, base_family = base_family)+
   theme(text = element_text(size=base_size, family = base_family),
           panel.background = element_rect(colour = NA),
           plot.background = element_rect(colour = NA),
           plot.title=element_text(size = base_size, family= base_family, margin = margin(0,0, 0,0,'cm')),
           panel.border = element_rect(colour = NA),
           axis.title.y =       element_text(angle=90, margin = margin(0, 0.1, 0, 0,'cm'), size=base_size, family = base_family ),
           axis.title.y.right = element_text(angle=90, margin = margin(0, 0, 0, 0,'cm'), size=base_size, family = base_family),
           axis.title.x = element_text(margin = margin(0,0,0,0,'cm'), size=base_size, family = base_family),
           axis.title.x.top = element_text(margin = margin(0,0,0,0,'cm'), size=base_size, family = base_family),
           axis.text.x = element_text(margin = margin(0.2,0,0.1,0,'cm'), size=base_size),
           axis.text.x.top = element_text(margin = margin(0.1,0,0.2,0,'cm'), size=base_size),
           axis.text.y = element_text(margin =margin(0,0.3,0,0,"cm"), size=base_size),
           axis.text.y.right = element_text(margin =margin(0,0,0,0.3,"cm"), size=base_size),
           axis.line = element_line(colour="black"),
           axis.line.y = element_blank(),
           axis.ticks = element_line(),
           axis.ticks.y = element_blank(),
           axis.ticks.length = unit(-0.1, 'cm'),
           panel.grid.major = element_line(colour="#C2C2C2", linewidth = 0.25),
           panel.grid.minor = element_blank(),
           # panel.grid.major.x = element_blank(),
           legend.key = element_rect(colour = NA, size = base_size),
           legend.spacing = unit(0, 'cm'),
           legend.spacing.x = unit(0, 'cm'),
           legend.spacing.y = unit(0, 'cm'),
           legend.position = 'bottom',
           # legend.position = c(0,1),
           # legend.justification = c(0,1),
           legend.direction = "horizontal",
           legend.key.width= unit(1, "cm"), 
           legend.key.height= unit(0.3, "cm"),
           # legend.title = element_blank(),
           legend.text=element_text(size = base_size),
           legend.box.margin = margin(0.3,0.3,0.5,0.3,unit='cm'),
           plot.margin=unit(c(0.1,0.5,0.1, 0.5),"cm"),
           strip.background=element_rect(colour="#f0f0f0",fill="#f0f0f0"),
           strip.text = element_text(face="bold"))
  )
}

# scale_fill_nawra <- function(...){
#   library(scales)
#   discrete_scale("fill","Publication",manual_pal(values = c("#78be20","#004b87","#ffb81c","#41b6e6","#e4002b","#e87722","#fb9a99","#984ea3","#ffff33")), ...)
#   
# }

# scale_colour_nawra <- function(...){
#   library(scales)
#   discrete_scale("colour","Publication",manual_pal(values = c("#78be20","#004b87","#ffb81c","#41b6e6","#e4002b","#e87722","#fb9a99","#984ea3","#ffff33")), ...)
# }

scale_colour_manual_nawra <- function(labels=NULL,values=NULL,...){
  if (is.null(values)==T){
    values = c("#78be20","#004b87","#ffb81c","#41b6e6","#e4002b","#e87722","#fb9a99","#984ea3","#ffff33")
  }else{
    values = c("#78be20","#004b87","#ffb81c","#41b6e6","#e4002b","#e87722","#fb9a99","#984ea3","#ffff33")[values]
  }
    
  if (is.null(labels)==T){
    scale_colour_manual(values = values)  
  }
  else{
    scale_colour_manual(values = values, labels=labels)  
  }
  
}

palette_nawra = c("#78be20","#004b87","#ffb81c","#41b6e6","#e4002b","#e87722")
