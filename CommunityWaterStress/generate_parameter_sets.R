### model parameters ########
range_p <- list(
  init_loss = c(mean = 1,    sd = 0.25),   # inital loss(L)
  flush_vol = c(mean = 0.25, sd = 0.25),   # flush loss(L/day)
  roof_eff  = c(mean = 0.85, sd = 0.025),  # roof efficiency factor
  init_vol  = c(mean = 0.50, sd = 0.05),   #  #changed from the intial run 16/05/2020
  eff_tank  = c(mean = 0.88, sd = 0.03)    # -
)


generate_parameters <- function(range_par, n = 1000, seed = 1001) {
  set.seed(seed)
  
  pars <- as.data.frame(lapply(range_par, function(p) {
    rnorm(n, mean = p["mean"], sd = p["sd"])
  }))
  
  # Apply constraints (vectorised)
  pars$init_loss  <- pmax(pars$init_loss, 0)
  pars$flush_vol  <- pmax(pars$flush_vol, 0)
  pars$roof_eff   <- pmin(pars$roof_eff, 1)
  pars$init_vol   <- pmin(pars$init_vol, 1)
  
  return(pars)
}





get_param_list <- function(pars, ii, pars_survey) {
  p <- as.list(pars[ii, ])
  
  # add vector inputs
  p$ret_vol   <- pars_survey$ret_vol
  p$roof_size <- pars_survey$roof_size
  
  return(p)
}


select_parameter = function(ii=21, Nsamp = 1000, iseed = 1001){
  new_spec = build_tank_spec(Nsamp = Nsamp)
  pars <- generate_parameters(range_p, n = Nsamp, seed = iseed) 

  p <- get_param_list(pars, ii=ii, new_spec)
  pars_survey = data.frame(ret_vol = new_spec$'Storage_L', roof_size = new_spec$'Roof_area_m2', 
                           total_waterDemand = new_spec[,6+ii], no_pple = new_spec$'No_people')
  #surplus for the tank
  surplus = 0
  pars_survey$ret_vol = pars_survey$ret_vol + surplus
  #total water demand
  waterDemand = cbind(sapply(pars_survey$total_waterDemand, function(x) rep(x, 366*2)))
  
  p = vector(mode='list')
  p$'init_loss'  = pars$'init_loss'[ii]    # inital loss(L)
  p$'flush_vol' = pars$'flush_vol'[ii]   # flush loss(L/day)
  p$'roof_eff'  = pars$'roof_eff'[ii]    # roof efficiency factor
  p$'init_vol' = pars$'init_vol'[ii]
  p$'eff_tank' = pars$'eff_tank'[ii]
  #tank, roof, water demand are supposed to be vector inputs. 
  p$'ret_vol'   = pars_survey$'ret_vol'
  p$'roof_size' = pars_survey$'roof_size'

  return(list(parameters = p, water_demand = waterDemand)  )
}


