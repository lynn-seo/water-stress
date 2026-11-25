# file.exists(".Renviron")
# api_key <- Sys.getenv("OPENAI_API_KEY")

# if(Sys.info()["sysname"]=="Linux"){
#   ndir = paste0('/datasets/work/lw-niwra/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app')  
# }else{
#   ndir = '//fs1-cbr.nexus.csiro.au/{lw-niwra}/work/9_Rainwater_tank_analysis/4_Rainwater_tank_app/3_water_stress_forecast_app/0_app'
# }
# setwd(ndir)

# Load required packages -------------------------------
library(shinycssloaders)
library(httr2)
library(jsonlite)
library(shiny)
library(shinyjs)
library(shinythemes)
library(DT)
library(tidyverse)
library(scales)
library(ggridges)
library(gridExtra)
library(extrafont)
library(shinyBS)
library(bslib)
# library(bsicons)
# Load Helper files -------------------------------
source('CommunityWaterStress/PlotTheme.R')
source("CommunityWaterStress/plotting_functions.R")
source("CommunityWaterStress/masters_figures_helper.R")
source("CommunityWaterStress/masters_tables_helper.R")
source("CommunityWaterStress/teeter_ggplot-theme_MASTERSapp.R")
source('CommunityWaterStress/1_forecasted.R')
source('CommunityWaterStress/global.R')
source('CommunityWaterStress/generate_parameter_sets.R')
source('CommunityWaterStress/build_tank_spec.R')

folder <- "0_Historical/0_StressMetrics"
rds_files <- list.files(
  folder,
  pattern = "\\.rds$",
  full.names = TRUE
)

all_data <- lapply(rds_files, readRDS)

names(all_data) <- tools::file_path_sans_ext(
  basename(rds_files)
)


colour_pallete <<- list(
  reference_date = 'red',
  today = '#2E7D32', 
  projected_date = '#FF8F00'
)
###1. read obs
#load historical based model output, which ends at 31/03/2026

obs_hist <<- all_data$obs_hist
# initial_obs = read_obs(nfil_rf_inpu = paste0('1_Inputs/rf_input_',Sys.Date(),'.csv'))
# obs_hist <- initial_obs[  which(initial_obs$Date == '1915-04-01'):    which(initial_obs$Date == '2026-03-31'),]

###1. read last row in historical based model output 
last_row_results = list(sf2 = readRDS('0_Historical/lastRow_hist_output/sf2_lastDate_hist.rds'),
                        vol = readRDS('0_Historical/lastRow_hist_output/vol_lastDate_hist.rds'))






# Create Variables --------------------------------------------------------
latest_trn <- 2026
Year = c()
# Load data -------------------------------
# masters <- read.csv(paste0("data/CT_Masters_playerscores_1934-", latest_trn, ".csv"), stringsAsFactors = F)
#empty data
masters = data.frame(matrix(NA, 3,3))
Finish  = c()
Last_name = c()
# cutline <- read.csv(paste0("data/CT_Masters_cutline_1934-", latest_trn, ".csv"), stringsAsFactors = F)
# low_rounds <- read.csv(paste0("data/CT_Masters_lowrounds_1934-", latest_trn, ".csv"), stringsAsFactors = F)

# Deal with font issue ----------------------------------------------------
dir.create('~/.fonts')
file.copy("www/Arial Narrow.ttf", "~/.fonts")
system('fc-cache -f ~/.fonts')

# Create user interface -------------------------------
ui <- navbarPage(
        # useShinyjs(),
        #theme = shinytheme('flatly'),
        
        theme = "flatlyST_bootstrap_CTedit.css",
        inverse = F, 
        id = "norfolk",
        # App Title
        tags$div(tags$img(src="csiro_logo.png", width = 60, height = 58, style="float:left; margin-left: 5px; margin-right: 5px; margin-top: -15px")), 
        # About Tab ------------------------------------------------
        tabPanel( HTML("<b>Model information</b>"),
                 fluidRow(
                   column(12,
                          wellPanel(style = "background-color: #fff; border-color: #2c3e50;",
                                    includeHTML("www/water_stress_model_background.html")
                                    )
                          )
                   )
        ),
        tabPanel( HTML("<b>Rainwater stress summary</b>"),
                  fluidRow(
                      # column(2, style = "margin-top: 7px", align = "center", p("from")),
                    column(12, 
                             align = "center",
                           p(tags$b("Norfolk Island rainwater security scale", style = "font-size: 97%"), style = 'margin-top: 10px;')
                    )
                    ),
                  fluidRow(
                    column(6,align = "center",
                           wellPanel(style = "background-color: #fff; border-color: #2c3e50;" ,
                                     # bsAlert(anchorId = 'plotAlert1'),
                                     withSpinner(
                                       # plotOutput("boxplot_hf", height = 300 ),  
                                       echarts4rOutput('severity', height = '500px'),
                                       type = 0,
                                       image = "loading.gif"
                                     ),
                                     
                                     uiOutput(outputId = 'text_security_rating'
                                     )
                           )
                           
                    ),
                    column(6,align = 'center',
                           wellPanel(style = "background-color: #fff; border-color: #2c3e50;" ,
                                     # bsAlert(anchorId = 'plotAlert1'),
                                     echarts4rOutput('severity_projected', height = '500px'),
                                     uiOutput(outputId = 'text_security_rating_projected'
                                     )
                           )
                      
                    )
                  )
                    
                    
        ),
        # Yearly Tournaments ------------------------------------------------------
        tabPanel(HTML("<b>Water stress metrics</b>"),
                 useShinyjs(),
                 fluidRow(
                         column(9,
                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 1400px;",
                                          # plotOutput("par_yr", height = 680, click = "plot_click")
                                          fluidRow(column(12,
                                                          # bsAlert(anchorId = 'plotAlert2'),
                                                          withSpinner(
                                                            plotOutput("boxplot_hf", height = 300 ),  
                                                            type = 0,
                                                            image = "loading.gif"
                                                          )
                                                          
                                                          )
                                                   ),
                                          fluidRow(column(12,plotOutput("boxplot_vol", height = 300)
                                          )
                                          ),
                                          fluidRow(column(12,plotOutput("boxplot_sf", height = 300)
                                                          )
                                                   ),
                                          fluidRow(column(12,plotOutput("boxplot_sf2", height = 300)
                                                          )
                                          )
                                          
                                          )
                                         
                                ),
                         column(3,
                                fluidRow(column(12,
                                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 130px;",
                                                          
                                                          fluidRow(column(2, align = 'center',
                                                                          p(tags$b("Mode ", style = "font-size: 97%"), style = 'margin-top: 35px;')
                                                          ),
                                                          column(10,
                                                                 
                                                                 radioButtons(inputId = 'modelMode', 
                                                                              label = NULL,
                                                                              choiceValues =  c('hist', 'fore'),
                                                                              choiceNames = c('Current - comparison of current water stress to historical water stress',
                                                                                              'Projected - comparison of projected water stress to historical water stress'), 
                                                                              selected ='hist' 
                                                                 )
                                                          )
                                                          )
                                                          
                                                )
                                )
                                ),
                                
                                fluidRow(column(12, 
                                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 500px;",
                                                          tags$style(type='text/css', '#description_graph {white-space: pre-wrap;}'),
                                                          fluidRow(
                                                                  # column(2, style = "margin-top: 7px", align = "center", p("from")),
                                                                  column(5, 
                                                                         align = "center",
                                                                         p(tags$b("Analysis starting date:", style = "font-size: 97%"), style = 'margin-top: 10px;'),
                                                                         p(tags$b("Time step to display:", style = "font-size: 97%"), style = 'margin-top: 28px;'),
                                                                         p(tags$b("Plot type:", style = "font-size: 97%"), style = 'margin-top: 38px;')
                                                                         ),
                                                                   # column(5, style = "margin-top: 7px", align = "center", p("to the current")),
                                                                   column(7, align = "left",
                                                                          
                                                                          selectInput(inputId = "start_year",
                                                                                      label = NULL,
                                                                                      choices = seq(1915, 1970, 1), 
                                                                                      selected = 1970),
                                                                          selectInput(inputId = "temporal",
                                                                                      label = NULL,
                                                                                      choices = c('daily', 'monthly', 'seasonal', 'yearly'), 
                                                                                      selected = 'monthly'),
                                                                          radioButtons(inputId = "plot_type",
                                                                                       label = NULL,
                                                                                       choiceNames = c('Line plot', 'Exeedance probability plot','Box-whiskers plot'), 
                                                                                       choiceValues = c('line', 'cdf','boxWhisker'),
                                                                                       selected  = 'line')
                                                                          
                                                                   )
                                                          
                                                          ),
                                                          fluidRow(column(12, 
                                                                          verbatimTextOutput(
                                                                            outputId = 'description_graph'
                                                                            )
                                                                          )
                                                          ),
                                                          fluidRow(column(1,align='right',
                                                                          div(style = "margin-top:10px;",
                                                                               actionButton(inputId = "info_date2", label=NULL,icon = icon("info"),
                                                                                            class = "btn-xs", width = '15px'
                                                                               ) 
                                                          )),
                                                                   column(11,
                                                                          dateInput(
                                                                            inputId = "date2",
                                                                            label = "Date of reference value",
                                                                            value = as.Date("07-02-2020", format = "%d-%m-%Y"),
                                                                            min = as.Date("1970-07-01"),
                                                                            max = Sys.Date(),
                                                                            format = "dd-mm-yyyy",
                                                                            weekstart = 1
                                                                          )
                                                                          )
                                                                   )
                                                          
                                                          
                                                          )
                                                )),
                                
                                
                                div(id = 'forecast_panel',
                                fluidRow(column(12, 
                                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 250px;",
                                                          # p(tags$b("Forecast rainfall data:", style = "font-size: 102%")),
                                                          fluidRow(column(12,align = 'center',
                                                                          p(tags$b("Projected rainfall parameters", style = "font-size: 105%"), style = 'margin-top: 0px;')
                                                          )
                                                          ),
                                                          fluidRow(
                                                            column(1,align = 'right',
                                                                   div(style = "margin-top:10px;",
                                                                     actionButton(inputId = "info_forecast", label=NULL,icon = icon("info"),
                                                                                    class = "btn-xs", width = '15px'
                                                                                    ) 
                                                                       )
                                                                   ),
                                                            column(7, 
                                                                   align = "center",
                                                                   p(tags$b("Projection time period (days):", style = "font-size: 90%"), style = 'margin-top: 10px;'),
                                                                   p(tags$b("Assumed future rainfall (exceedance probability, %):",  style = "font-size: 90%"), style = 'margin-top: 15px;text-align:left')
                                                                   
                                                                  ),
                                                            # column(5, style = "margin-top: 7px", align = "center", p("to the current")),
                                                            column(4, align = "center",
                                                                   selectInput(inputId = "days_to_forecast",
                                                                               label = NULL,
                                                                               choices = c(7, 14, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120,
                                                                                           130, 140, 150), 
                                                                               selected = 14),
                                                                   # br(),
                                                                   selectInput(inputId = "rain_percentile",
                                                                               label = NULL,
                                                                               choices = c('1%', '5%', '10%', '20%', '30%', '40%', '50%', '60%', '70%', '80%', '90%', '99%','No rainfall'), 
                                                                               selected = '30%'
                                                                   )
                                                                   
                                                                  )
                                                          
                                                          ),
                                                          br(),
                                                          
                                                          fluidRow(column(12, align = "center",
                                                                          actionButton(inputId = "run", label = "Run community water stress model", icon = icon("play"), class = "btn btn-primary btn-sm", 
                                                                                       width = '100%',   style = "height:50px; font-size: 110%")
                                                                          )
                                                                   )
                                                          )
                                                )
                                          )
                                ),
                                      fluidRow(column(12
                                                      ,
                                              # Error Message Appearance
                                              tags$head(tags$style(HTML(".shiny-output-error-validation { font-style: italic; font-size: 125%; }"))),
                                              
                                               wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 500px;",
                                                         tags$style(type='text/css', '#text_housesfail {white-space: pre-wrap;}'),
                                                         
                                                         verbatimTextOutput("text_housesfail")
                                                         # htmlOutput("housesfail_info")
                                                         # ,htmlOutput("sf2_info"), htmlOutput("storage_info")  
                                                         )
                                              ))
                                
                                )
                         )
                 ),
        # Leaderboards and Historical Tables -------------------------------------------------------
        tabPanel(HTML("<b>Rainfall time series</b>"),
                 fluidRow(
                         column(6,
                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 800px;",
                                          fluidRow(style = "margin-top: 25px;",
                                                  column(12, 
                                                         p(tags$b("Historical rainfall ", style = "font-size: 175%; font-family:Helvetica; color:#4c4c4c; text-align:left;"))
                                                         )
                                                  ),
                                          fluidRow(column(3,align = 'right',
                                                          style = "padding-top:8px;",
                                                          p(tags$b("Display start date", style = "font-size: 100%; font-family:Helvetica; color:#4c4c4c; text-align:left;"))
                                                          ),
                                                   column(2,align = 'left',
                                                          selectInput(inputId = "start_year_2",
                                                                      label = NULL,
                                                                      choices = seq(1915, 1975, 1), 
                                                                      selected = 1970)
                                                          ),
                                                   column(2
                                                          ),
                                                   column(3,align= 'right',
                                                          style = "padding-top:8px;",
                                                          p(tags$b("Time step to display", style = "font-size: 100%; font-family:Helvetica; color:#4c4c4c; text-align:left;"
                                                                   )
                                                            )
                                                   ),
                                                   column(2,align = 'left',
                                                          selectInput(inputId = "time_scale_2",
                                                                      label = NULL,
                                                                      choices = c('Daily', 'Monthly', 'Yearly'), 
                                                                      selected = 'Yearly')
                                                   )
                                          ),
                                          fluidRow(column(12,
                                                          plotOutput("plot_rainfall", height = 650)
                                                          )
                                                   )
                                          # ,
                                          # DTOutput("lb_yearly_table")
                                          )
                                ),
                         column(6,
                                wellPanel(style = "background-color: #fff; border-color: #2c3e50; height: 800;",
                                          div(id = 'forecast_panel2',
                                          fluidRow(style = "margin-top: 25px; margin-bottom: -10px;",
                                                   column(12, 
                                                          p(tags$b("User defined projected rainfall", style = "font-size: 150%; font-family:Helvetica; color:#4c4c4c; text-align:left;"))
                                                          )
                                                   ),
                                          fluidRow(column(12, 
                                                          bsAlert(anchorId = 'plotAlert2'),
                                                          plotOutput("plot_forecasted_rainfall", height = 630)
                                                          )
                                            
                                                  )
                                          ),
                                          hr(),
                                          fluidRow(
                                                   ),
                                          br()
                                          # ,
                                          # DTOutput("lb_historical_table")
                                          )
                                )
                         )
                 ),
        
        # Footer -------------------------------
        hr(style = "border-color: #cbcbcb;"),
        fluidRow(
                column(9,
                       # p("All of the data used to generate this app were obtained from ", tags$a(href = "http://www.masters.com/en_US/tournament/index.html", "Masters.com", target = "_blank"), ".", style = "font-size: 85%"),
                       # p("App created by ", tags$a(href = "https://www.cteeter.ca", "Chris Teeter", target = "_blank"), " in January 2019", HTML("&bull;"),
                       #   "Find the code on Github:", tags$a(href = "https://github.com/cjteeter/ShinyTeeter/tree/master/3_MastersGolf", tags$i(class = "fa fa-github", style = "color:#5000a5"), target = "_blank"), style = "font-size: 85%"),
                       p("Send a Question or Feedback : ", tags$a(href = "lynn.seo@csiro.au", tags$i(class = "fa fa-envelope", style = "color:#990000"), target = "_blank"), style = "font-size: 85%"),
                       p(tags$em("Last updated: ", Sys.Date()), style = "font-size:75%")),
                column(3, align = "right",
                       conditionalPanel(
                               condition = "input.masters_golf == 'Scoring Averages' | input.masters_golf == 'Player Pages'",
                               p(tags$em("Check the box below to change the colour scheme of the distributions to one that is more easily read by those with color blindness.", style = "font-size: 70%; font-family:Helvetica")),
                               checkboxInput("col_blind", label = "Colourblind?", value = F)))
                ),
        windowTitle = "Norfolk Island Community Water Stress Model"
)

# Server logic -----------------------------------
        
server <- function(input, output, session) {
  
  forecasted <- reactiveVal(NULL)
  forecasted_out <- reactiveVal(NULL)
  model_state <- reactiveVal(NULL)
  model_state("1") 

  
  observeEvent(input$start_year, {
    
    min_date <- as.Date(paste0(input$start_year, "-07-01"))
    
    updateDateInput(
      session,
      inputId = "date2",
      min = min_date,
      max = Sys.Date(),
      value = if (is.null(input$date2) || input$date2 < min_date)
        min_date
      else
        input$date2
    )
    
  })
  
  
  observeEvent(input$plot_type, {
    
    choices <- if (input$plot_type == "boxWhisker") {
      c(
        "This day for each year" = "daily",
        "This month for each year" = "monthly",
        "This season for each year" = "seasonal",
        "Yearly (July to June)" = "yearly"
      )
    } else {
      c(
        "Daily" = "daily",
        "Monthly" = "monthly",
        "Seasonal" = "seasonal",
        "Yearly (July to June)" = "yearly"
      )
    }
    
    updateSelectInput(
      session,
      "temporal",
      choices = choices,
      selected = isolate(input$temporal)
    )
  })
  
  
  
  observeEvent(input$run,{
    shinyjs::hide("run")
    shinyjs::disable("run")
    showModal(
      modalDialog(
        title = NULL,
        tags$img(src = "loading.gif", height = "50px"),
        "Running Community Water Stress model for hypothetical rainfall scenario...",
        footer = NULL,
        easyClose = FALSE
      )
    )
    
    if (input$rain_percentile=='No rainfall'){
      rainpercentile = 0
    }else{
      rainpercentile = 100 - as.numeric(str_sub(input$rain_percentile,1,-2))
    }
    
    p_rain <<- rainpercentile
    
    forecasted(
      add_forecast_data(  obs = obs_hist,  ndays_add = as.numeric(input$days_to_forecast), basePercentile = rainpercentile)
    ) 
    # test_forecasted <<-forecasted()
    days_forecast <<- as.numeric(input$days_to_forecast)
    forecasted_out(
      run_model(forecasted_data = forecasted(), Nsamp = 200)
    )  
    
    on.exit(removeModal(), add = TRUE)
    
    model_state('3')
    
    shinyjs::show("run")
    shinyjs::enable("run")
    
  })
  
  
  
  observeEvent(input$modelMode,{
    if (input$modelMode=='hist'){
      model_state('1')  
    }else if(input$modelMode=='fore'){
      model_state('2')
    }
  })
  
  
  observe({
    if (input$modelMode=='hist'){
      
      shinyjs::hide(id = 'forecast_panel')
      shinyjs::hide(id = 'forecast_panel2')
      forecasted(NULL)
      forecasted_out(NULL)
      
    }else if (input$modelMode=='fore'){
      
      # print(model_state)
      shinyjs::show(id = 'forecast_panel')
      shinyjs::show(id = 'forecast_panel2')
    }
  })
  
  
  severity_obj = reactive({
    severity_plot(hf = all_data[paste0('hf_daily_ensemble_summary')], forecasted_output = NULL)
  })
  
  severity_projected_obj = reactive({
    severity_plot(hf = all_data[paste0('hf_daily_ensemble_summary')], forecasted_output = forecasted_out())
  })
  
  
  output$severity <- renderEcharts4r({
    print(severity_obj())
    
  })
  
  
  output$severity_projected <- renderEcharts4r({
    print(severity_projected_obj())
    
  })
  
  
  
  
  historical_rainfall_obj = reactive({
    # req(forecasted())
    
    # plot_forecasted(obs = obs_hist)
    plotting_rainfall(obs_hist = obs_hist, start_year = input$start_year_2, time_scale = input$time_scale_2)
  })
  
  forecasted_rainfall_obj = reactive({
    req(forecasted())
    
    plotting_forecasted(forecasted= forecasted())
  })
  
  
  
  
  housesfail_obj <- reactive({
    
      
      if (input$plot_type=='line'){
        
        line_graph_full_record(initial_output=NULL,
                               forecasted_output = forecasted_out(),
                               days_forecast = days_forecast,
                               name_metric = 'hf',
                               temporal_resolution = input$temporal,
                               return_data=TRUE, 
                               start_year =  input$start_year, 
                               date_to_highlight = input$date2, 
                               daily_rep_df = all_data[[paste0(  'hf_daily_ensemble_summary')]], 
                               rep_df =  all_data[[paste0('hf','_',input$temporal,'_ensemble_summary')]]
        )  
        
      } else if (input$plot_type=='boxWhisker'){
        
        boxwhisker_every_year(
          name_metric = "hf",
          forecasted_output = forecasted_out(),
          days_forecast = days_forecast,
          temporal_resolution = input$temporal,
          return_data = TRUE, 
          start_year = input$start_year, 
          date_to_highlight = input$date2, 
          all_data = all_data
        )
        
      }else if (input$plot_type =='cdf'){
        
        cdf_plot(
          name_metric = "hf",
          forecasted_output = forecasted_out(),
          days_forecast = days_forecast,
          temporal_resolution = input$temporal,
          obs_hist = obs_hist,
          return_data = TRUE, 
          start_year = input$start_year, 
          date_to_highlight = input$date2, 
          daily_rep_df = all_data[[paste0(  'hf_daily_ensemble_summary')]], 
          rep_df =  all_data[[paste0('hf','_',input$temporal,'_ensemble_summary')]]
        )
      }  
      
    
  })
  
  
  # observe({
  #   #when projected, but model has not run
  #   if (model_state()=='2'){
  #     shinyjs::hide(output$text_housesfail)
  #   }else{
  #     shinyjs::show(output$text_housesfail)
  #   }  
  # })
  
  
  
  output$text_housesfail <- renderText({
    if (!model_state()=='2'){
      req(housesfail_obj())
      
    if (input$plot_type=='boxWhisker'){
    
    binded_output_long <- housesfail_obj()$data
    df_sf =  sf_obj()$data
    df_sf2 =  sf2_obj()$data
    df_vol =  storage_obj()$data
    
    latest_date <<- max(as.Date(binded_output_long$date), na.rm = TRUE)
    latest = list()
    latest$'hf' <- dplyr::filter(
      binded_output_long,
      as.Date(date) == latest_date
    )
  
    latest_date <- max(as.Date(df_sf$date), na.rm = TRUE)
    
    latest$'sf' <- dplyr::filter(      df_sf,      as.Date(date) == latest_date    )
    latest$'sf2' <- dplyr::filter(      df_sf2,      as.Date(date) == latest_date    )
    latest$'vol' <- dplyr::filter(      df_vol,      as.Date(date) == latest_date    )
    
    q_list = list(hf =  quantile(      latest$'hf'$waterStress,     probs = c(0.25, 0.5, 0.75),      na.rm = TRUE    ), 
                  sf = quantile(      latest$'sf'$waterStress,     probs = c(0.25, 0.5, 0.75),      na.rm = TRUE    ), 
                  sf2 = quantile(      latest$'sf2'$waterStress,     probs = c(0.25, 0.5, 0.75),      na.rm = TRUE    ),
                  vol = quantile(      latest$'vol'$waterStress,     probs = c(0.25, 0.5, 0.75),      na.rm = TRUE    ) 
    )
    
    if (input$modelMode =='hist'){
      today_date <<- latest_date
      sprintf(
        paste(
          # 
          "Today: %s",
          "\n-------------------------",
          "\nMax. rainwater system failure (%% households)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMin. storage volume (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMax. daily shortfall (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMax. cumulative shortfall (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------"
          
        ),
        
        today_date,
        q_list$hf[[1]],        q_list$hf[[2]],        q_list$hf[[3]],
        q_list$vol[[1]],        q_list$vol[[2]],        q_list$vol[[3]],
        q_list$sf[[1]],        q_list$sf[[2]],        q_list$sf[[3]],
        q_list$sf2[[1]],        q_list$sf2[[2]],        q_list$sf2[[3]]
        
      )
    }else if(input$modelMode =='fore'){
      
      sprintf(
        paste(
          "Today: %s",
          "\nProjected date: %s",
          "\nProjected time period (days): %s",
          "\nAssumed future rainfall (%%): %s",
          "\n-------------------------",
          "\nMax. rainwater system failure (%% households)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMin. storage volume (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMax. daily shortfall (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------",
          "\nMax. cumulative shortfall (ML)",
          "\n25th percentile: %.3f",
          "\nMedian: %.3f",
          "\n75th percentile: %.3f",
          "\n-------------------------"
          
        ),
        today_date, latest_date,
        days_forecast,
        p_rain,
        q_list$hf[[1]],        q_list$hf[[2]],        q_list$hf[[3]],
       q_list$vol[[1]],        q_list$vol[[2]],        q_list$vol[[3]],
        q_list$sf[[1]],        q_list$sf[[2]],        q_list$sf[[3]],
        q_list$sf2[[1]],        q_list$sf2[[2]],        q_list$sf2[[3]]
      )
    }
    
    }else if(input$plot_type == c('line')){
      
      # #TODO delete
      # testhousesfail_obj <<- housesfail_obj()$data
      #df_hf= testhousesfail_obj
      df_hf = housesfail_obj()$data
      df_vol = storage_obj()$data
      df_sf =   sf_obj()$data
      df_sf2 =   sf2_obj()$data
      
      reference_date = housesfail_obj()$reference_date
      today = housesfail_obj()$today
      
      ref_df_hf = housesfail_obj()$reference_df
      ref_df_vol = storage_obj()$reference_df
      ref_df_sf =   sf_obj()$reference_df
      ref_df_sf2 =   sf2_obj()$reference_df
      
      q_list = list(hf = last(df_hf$stress), 
                    vol = last(df_vol$stress), 
                    sf = last(df_sf$stress), 
                    sf2 = last(df_sf2$stress)
                    )
      

      
      if (input$modelMode =='hist'){
        
        sprintf(
          paste(
            # 
            # "Reference date: %s",
            "\nToday: %s",
            "\n-------------------------",
            "\nMax. rainwater system failure (%% households)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMin. storage volume (ML)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMax. daily shortfall (ML)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMax. cumulative shortfall (ML)",
            "\nMedian: %.3f",
            "\n-------------------------"

          ),
          
          # reference_date, 
          today,
          q_list$hf,             q_list$vol    ,     q_list$sf,               q_list$sf2
        )
        
      }else if(input$modelMode =='fore'){
        projected_date = housesfail_obj()$projected_date
        
        sprintf(
          paste(
            # "Reference date: %s",
            "\nToday: %s",
            "\nProjected date: %s",
            "\nProjected time period (days): %s",
            "\nAssumed future rainfall (%%): %s",
            "\n-------------------------",
            "\nMax. rainwater system failure (%% households)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMin. storage volume (ML)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMax. daily shortfall (ML)",
            "\nMedian: %.3f",
            "\n-------------------------",
            "\nMax. cumulative shortfall (ML)",
            "\nMedian: %.3f",
            "\n-------------------------"
            
                  ),
          # reference_date, 
          today, projected_date,          days_forecast,          p_rain,
          q_list$hf,  q_list$vol    ,             q_list$sf,               q_list$sf2
        )
      }
      
    }else if(input$plot_type == c('cdf')){
      
      reference_date = housesfail_obj()$reference_date
      today = housesfail_obj()$today

      q_med_list= list(hf = housesfail_obj()$median_df, 
             vol = storage_obj()$median_df, 
             sf = sf_obj()$median_df, 
             sf2 = sf2_obj()$median_df)
      
      q_list= list(hf = housesfail_obj()$error_bar_df, 
                   vol = storage_obj()$error_bar_df, 
                   sf = sf_obj()$error_bar_df, 
                   sf2 = sf2_obj()$error_bar_df)

      testq_med_list <<- q_med_list
      q_med_list = testq_med_list
      testq_list <<- q_list
      q_list = testq_list
      
      if (input$modelMode =='hist'){
        # today_date <<- latest_date
        sprintf(
          paste(
            # 
            # "Reference date: %s",
            "\nToday: %s",
            "\n-------------------------",
            "\nMax. rainwater system failure (%% households)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMin. storage volume (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMax. daily shortfall (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMax. cumulative shortfall (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------"
            
          ),
          
          # reference_date,
          today,
          q_list$hf$ymin[2], q_med_list$hf$y[2],q_list$hf$ymax[2], q_list$vol$ymin[2], q_med_list$vol$y[2],q_list$vol$ymax[2],
          q_list$sf$ymin[2], q_med_list$sf$y[2],q_list$sf$ymax[2],  q_list$sf2$ymin[2], q_med_list$sf2$y[2],q_list$sf2$ymax[2]
        )
        
      }else if(input$modelMode =='fore'){
        projected_date = housesfail_obj()$projected_date
        sprintf(
          paste(
            # "Reference date: %s",
            "\nToday: %s",
            "\nProjected date: %s",
            "\nProjected time period (days): %s",
            "\nAssumed future rainfall (%%): %s",
            "\n-------------------------",
            "\nMax. rainwater system failure (%% households)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMin. storage volume (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMax. daily shortfall (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------",
            "\nMax. cumulative shortfall (ML)",
            "\n25th percentile: %.3f",
            "\nMedian: %.3f",
            "\n75th percentile: %.3f",
            "\n-------------------------"
            
            
          ),
          # reference_date, 
          today,       projected_date,   days_forecast,          p_rain,
          q_list$hf$ymin[3], q_med_list$hf$y[3],q_list$hf$ymax[3], q_list$vol$ymin[3], q_med_list$vol$y[3],q_list$vol$ymax[3],
          q_list$sf$ymin[3], q_med_list$sf$y[3],q_list$sf$ymax[3],  q_list$sf2$ymin[3], q_med_list$sf2$y[3],q_list$sf2$ymax[3]
        )
        
      }
      
    }
      
      
      
    }
  })


  
  
  
      
  sf_obj <- reactive({
    if (input$plot_type=='line'){
      
      line_graph_full_record(initial_output=NULL,
                             forecasted_output = forecasted_out(),
                             days_forecast = days_forecast,
                             name_metric = 'sf',
                             temporal_resolution = input$temporal,
                             return_data=TRUE, 
                             start_year =  input$start_year, 
                             date_to_highlight = input$date2, 
                             daily_rep_df = all_data[[paste0(  'sf_daily_ensemble_summary')]], 
                             rep_df =  all_data[[paste0('sf','_',input$temporal,'_ensemble_summary')]]
      )  
      
    } else if (input$plot_type=='boxWhisker'){
      
      boxwhisker_every_year(
        name_metric = "sf",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        all_data = all_data
      )
      
    }else if (input$plot_type =='cdf'){
      
      cdf_plot(
        name_metric = "sf",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        obs_hist = obs_hist,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        daily_rep_df = all_data[[paste0(  'sf_daily_ensemble_summary')]], 
        rep_df =  all_data[[paste0('sf','_',input$temporal,'_ensemble_summary')]]
      )
    }
    
  })
  
  sf2_obj <- reactive({
    if (input$plot_type=='line'){
      
      line_graph_full_record(initial_output=NULL,
                             forecasted_output = forecasted_out(),
                             days_forecast = days_forecast,
                             name_metric = 'sf2',
                             temporal_resolution = input$temporal,
                             return_data=TRUE, 
                             start_year =  input$start_year, 
                             date_to_highlight = input$date2, 
                             daily_rep_df = all_data[[paste0(  'sf2_daily_ensemble_summary')]], 
                             rep_df =  all_data[[paste0('sf2','_',input$temporal,'_ensemble_summary')]]
      )  
      
    } else if (input$plot_type=='boxWhisker'){
      
      boxwhisker_every_year(
        name_metric = "sf2",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        all_data = all_data
      )
      
    }else if (input$plot_type =='cdf'){
      
      cdf_plot(
        name_metric = "sf2",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        obs_hist = obs_hist,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        daily_rep_df = all_data[[paste0(  'sf2_daily_ensemble_summary')]], 
        rep_df =  all_data[[paste0('sf2','_',input$temporal,'_ensemble_summary')]]
      )
    }
    
    
    
    })
  
  storage_obj <- reactive({
    if (input$plot_type=='line'){
      
      line_graph_full_record(initial_output=NULL,
                             forecasted_output = forecasted_out(),
                             days_forecast = days_forecast,
                             name_metric = 'vol',
                             temporal_resolution = input$temporal,
                             return_data=TRUE, 
                             start_year =  input$start_year, 
                             date_to_highlight = input$date2, 
                             daily_rep_df = all_data[[paste0(  'vol_daily_ensemble_summary')]], 
                             rep_df =  all_data[[paste0('vol','_',input$temporal,'_ensemble_summary')]]
      )  
      
    } else if (input$plot_type=='boxWhisker'){
      
      boxwhisker_every_year(
        name_metric = "vol",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        all_data = all_data
      )
      
    }else if (input$plot_type =='cdf'){
      
      cdf_plot(
        name_metric = "vol",
        forecasted_output = forecasted_out(),
        days_forecast = days_forecast,
        temporal_resolution = input$temporal,
        obs_hist = obs_hist,
        return_data = TRUE, 
        start_year = input$start_year, 
        date_to_highlight = input$date2, 
        daily_rep_df = all_data[[paste0(  'vol_daily_ensemble_summary')]], 
        rep_df =  all_data[[paste0('vol_',input$temporal,'_ensemble_summary')]]
      )
    }
    }) 

  
  #alert, generating plots
  observeEvent(c(input$temporal,input$plot_type, input$start_year,  input$date2, input$run),{
    createAlert(session, anchorId = "plotAlert1", alertId = "errAlert1", title = "", content = "Generating plots...", append = T)
    createAlert(session, anchorId = "plotAlert2", alertId = "errAlert2", title = "", content = "Generating plots...", append = T)  
  })
  
  
  
  observe({
    # print(model_state())
    if (model_state()=='1'){
      
      # print('!!')
      # createAlert(session, anchorId = "plotAlert2", alertId = "errAlert2", title = "", content = "To view projected results, run the model after selecting the projected rainfall parameters.", append = T)  
      createAlert(session, anchorId = "plotAlert1", alertId = "errAlert1", title = "", content = "Generating plots...", append = T)
      createAlert(session, anchorId = "plotAlert2", alertId = "errAlert2", title = "", content = "Generating plots...", append = T)
      
      shinyjs::show('severity')
      closeAlert(session, 'errAlert1')
      shinyjs::show('text_security_rating')
      shinyjs::hide('severity_projected')
      shinyjs::hide('text_security_rating_projected')
      
      shinyjs::show('text_security_rating2')
      
      
      output$boxplot_hf <- renderPlot({
        print(housesfail_obj()$plot)  
      }, res = 80)  
      
      
      output$boxplot_vol <- renderPlot({
        print(storage_obj()$plot)
        
      } , res = 80 , height = 300)
      
      output$boxplot_sf <- renderPlot({
        print(sf_obj()$plot)
      }, res = 80, height = 300)
      
      output$boxplot_sf2 <- renderPlot({
        
        print(sf2_obj()$plot)
        closeAlert(session, 'errAlert1')
        closeAlert(session, 'errAlert2')
        
      }, res = 80, height = 300)
      
      output$plot_forecasted_rainfall <- renderPlot({}, res = 80,height = 300)
      
      
    }else if(model_state()=='2'){
      
      closeAlert(session, 'errAlert1')
      closeAlert(session, 'errAlert2')
      createAlert(session, "plotAlert1", "errAlert1", title = "", content = "To view projected results, run the model after selecting the projected rainfall parameters.", append = T)  
      createAlert(session, "plotAlert2", "errAlert2", title = "", content = "To view projected results, run the model after selecting the projected rainfall parameters.", append = T)  
      
      shinyjs::hide('severity')
      shinyjs::hide('severity_projected')
      shinyjs::hide('text_security_rating')
      shinyjs::hide('text_security_rating2')
      output$boxplot_hf <- renderPlot({ }, res = 80)  
      output$boxplot_sf2 <- renderPlot({}, res = 80, height = 300)
      
      output$plot_forecasted_rainfall <- renderPlot({}, res = 80,height = 300)
      
      output$boxplot_sf <- renderPlot({ }, res = 80, height = 300)
      output$boxplot_vol <- renderPlot({    }   , res = 80 , height = 300)
      
      
    }else if(model_state()=='3'){
      # showModal(
      #   modalDialog(
      #     title = NULL,
      #     # tags$img(src = "loading.gif", height = "50px"),
      #     "Generating plots...",
      #     footer = NULL,
      #     easyClose = FALSE
      #   )
      # )
      createAlert(session, anchorId = "plotAlert1", alertId = "errAlert1", title = "", content = "Generating plots...", append = T)
      createAlert(session, anchorId = "plotAlert2", alertId = "errAlert2", title = "", content = "Generating plots...", append = T)  
      shinyjs::hide('plotAlert1')
      shinyjs::show('severity')
      shinyjs::show('severity_projected')
      shinyjs::show('text_security_rating')
      shinyjs::show('text_security_rating_projected')
      shinyjs::show('text_security_rating2')
      
      output$boxplot_hf <- renderPlot({
        print(housesfail_obj()$plot)  
      }, res = 80, height = 300)  
      
      output$boxplot_vol <- renderPlot({
        print(storage_obj()$plot)
      } , res = 80, height = 300)
      
      output$boxplot_sf <- renderPlot({
        print(sf_obj()$plot)
      }, res = 80, height = 300)
      
      
      output$boxplot_sf2 <- renderPlot({
        
        print(sf2_obj()$plot)
        closeAlert(session, 'errAlert2')
      }, res = 80, height = 300)
      
      closeAlert(session, 'errAlert1')
      closeAlert(session, 'errAlert2')
      
      output$plot_forecasted_rainfall <- renderPlot({
        
        
        print(forecasted_rainfall_obj())
      }, res = 80 , height = 700)
      
      
      
      on.exit(removeModal(), add = TRUE)
    }
    
  })
  
  
  output$text_security_rating <- renderUI({
    
    # if (input$modelMode == "hist") {
      HTML(paste0(
        "Under current mode the rainwater security risk is <b>",
        security_rating,
        "</b> (based on median ensemble value)."
      ))
  })
  
  
  output$text_security_rating_projected <- renderUI({
    
    
      HTML(paste0(
        "Under projected mode the rainwater security risk is <b>",
        security_rating,
        "</b> (based on median ensemble value)."
      ))
    
    
  })
  
  
  # output$text_security_rating2 <- renderUI({
  #   
  #   if (input$modelMode == "hist") {
  #     HTML(paste0(
  #       "The current water security rating is <b>",
  #       security_rating,
  #       "</b>,", 
  #       '\nwhere ',security_rating,' is simply reporting the current category from the Rainwater stress summary tab (ie Low-moderate, High, Very-high etc).'
  #     ))
  #   } else {
  #     HTML(paste0(
  #       "The projected water security rating is <b>",
  #       security_rating,
  #       "</b>,",
  #       '\nwhere ',security_rating,' is reporting what the water security rating would be at the end of the projected timeframe (ie if the range of values straddles multiple categories it would be ',min_security_rating,' to ',security_rating,' e.g. Low-moderate to High  or Severe to Extreme.'
  #     ))
  #   }
  #   
  # })
  
    output$description_graph <- renderText({
    
      if (input$modelMode=='hist'){
        date_text = 'today'  
        proj_text =''
        addtional_text = '.'
      }else if(input$modelMode=='fore'){
        date_text = 'projected date'  
        proj_text = 'projected value '
        addtional_text = ", and oragne dot and line display projected date's value."
      }
      
      
      
      if (input$plot_type=='boxWhisker'){
        text1 = paste0(
          "This plot provides a way of comparing current levels of water stress (highlighted yellow) to levels of water stress at the same time in preceding year. These box-whiskers plots display 5%, 25%, 50%, 75%, 95% values of the 300-model ensemble.",
          'The horizontal red line and red boundary indicate the median value, 25th-to-75th percentile values from the 300 model ensemble for the reference date.'
        )
        text2 <- switch(
          input$temporal,
          daily = paste0(
            " These plots compare  ",date_text,"'s values with values from the same day for each year back to ",
            input$start_year, "."
          ),
          monthly = paste0(
            " These plots compare ",date_text,"'s values with the max/min values for the 30-day window centred around ",date_text,"'s date for each year back to ",
            input$start_year, "."
          ),
          seasonal = paste0(
            " These plots compare ",date_text,"'s values with the max/min values over each season for each year back to ",
            input$start_year, "."
          ),
          yearly = paste0(
            " These plots compare ",date_text,"'s values with the max/min values over each year back to ",
            input$start_year, "."
          ),
          ""
        )
      }else{
        text1 = switch(
          input$plot_type,  
          line = paste0("These line plots display the median value from the 300-model ensemble. Red dot and line display value of reference date, green dot and line display today's value",
                        addtional_text),
          cdf = paste0(
            "These probability exceedance plots display the probability that a value will be exceeded based on the historical data dating back to  ", 
            input$start_year, 
            ". The solid line shows the median value from the 300 model ensemble. The blue shaded boundary indicates the 25th and 75th percentile values of the 300 model ensemble. Red dot displays value of reference date, green dot displays today's value", addtional_text
          ),
          ""
        )
        text2 <- switch(
          input$temporal,
          daily = paste0(
            " The line chart shows the daily water stress metrics."
          ),
          monthly = paste0(
            " The line chart shows the most severe values for every month."
          ),
          seasonal = paste0(
            " The line chart shows the most severe values for every season."
          ),
          yearly = paste0(
            " The line chart shows the most severe values for every financial year(July to June)."
          ),
          ""
        )
        
        
      }
    
    
    
    paste0(text1, text2)
  })
  
  
    output$plot_rainfall <- renderPlot({
      print(historical_rainfall_obj())
    }, res = 80 , height = 500)
    
    
    
    observeEvent(input$'info_date2',{
      showModal(modalDialog(
        title = "Notable comparison dates",
        HTML('
        <ul>
          <li>ADF desalination plant arrived on Norfolk Island 7 February 2020
          <li>Water workshop with Emergency Management Australia was held 1 April 2019
        </ul>')
      ))
    })
  
  
  observeEvent(input$'info_forecast',{
    showModal(modalDialog(
      title = "Projection of future rainfall",
      HTML('The model allows users to assume future rainfall in respect to the percent exceedance value over he period of intrest based on data from 1970 to the current.
           The model considers 7 closest rainfall patterns based on percent exceedance value that users select.
           The future rainfall is projected for the number of days from today, users select.')
    ))
  })
  
  
  
  # output$'help_forecast' <- renderUI({
  #   htxt01 = 'The 1st version of river model transfers parameters based largely on proximity to a calibration gauge, '
  #   htxt02 = 'and partly influenced by length of record and the physical nature (e.g. rockineess) of the catchments.'
  #   htxt03 = '<br/>The 2nd version of river model is a modification of version 1 aimed at obtaining more spatial coherence of runoff characteristics. '
  #   htxt04 = 'It aims to reduce the pstial variance in mean runoff coefficient.'
  #   htxt11 = '<br/>1 GL = 1,000 ML'
  #   htxt12 = '<br/>Scenario A1 - 1st version of model with current development'
  #   htxt13 = '<br/>Scenario A2 - 2nd version of model with current development'
  #   htxt14 = '<br/>Scenario B1 - 1st version of model with potential future development'
  #   htxt15 = '<br/>Scenario B2 - 2nd version of model with potential future development'
  #   htxt5 = '<br/>Scenario D - future climate and potential future development'
  #   HTML(paste(htxt01, htxt02, htxt03, htxt04, htxt11,htxt12, htxt14               ))
  # })
    
      
  
}

# Run app -------------------------------
shinyApp(ui = ui, server = server)