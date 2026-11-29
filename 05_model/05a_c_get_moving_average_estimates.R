
get_rep_list <- function(model_dir_free,dates){
  
  rep_list = list()
  
  for(datex in dates){
    
      load(
        paste0(model_dir_free, "/", datex, "_report.RData")
      )

    
    # load(
    #   paste0(model_dir, "/", datex, "_report_vals.RData"),
    #   envir = environment()
    # )
    # 
    # 
    # load(paste0("./data/data_for_prediction/",final_gridname,"/",datex,"_events.RData"))
    
    
    #rep_list[[datex]]["rep"]=list(rep)
    #rep_list[[datex]]["rep_vals"]=report_vals
    
    rep_list[[datex]]["tau"] = rep$value["tau"]
    rep_list[[datex]]["rho"] = rep$value["rho"]
    
    
    rep_list[[datex]]["betas"] <- list(rep$par.fixed[names(rep$par.fixed) == "beta"])
    
    
  }
  
  return(rep_list)
  
}


moving_area_estimates <-function(model_dir_free,rep_list,dates){

  len_dates = length(dates)
  ma_estimates = list()
  
  for(idx in 1:len_dates){
    
    datex = dates[idx]
    
    
    ma_ids <- max(1, idx - 1):min(len_dates, idx + 1)
    
    ma_estimates[[datex]] <- lapply(
      names(rep_list[[datex]]),
      function(param) {
        
        # Extract parameter estimates across dates
        values <- lapply(
          ma_ids,
          function(x) rep_list[[dates[x]]][[param]]
        )
        
        # Calculate element-wise moving average
        Reduce(`+`, values) / length(values)
      }
    )
    
    names(ma_estimates[[datex]]) <- names(rep_list[[datex]])

  }
  
  saveRDS(ma_estimates, model_dir_free)
  return(ma_estimates)

}

