#05a run model

library(Matrix)
library(foreach)
library(doParallel)

source("./00b_helper_create_grid_name.R")
source("./05_model/05a_a_helper_run_model.R")
source("./05_model/05a_b_helper_parameter_grid.R")

source("./04b_a_helper_functions.R")

# cutoff = "2026-10-01"
# folder = "~/MasterThesis_AOC_DRC/05_model/model_quality_TRUE_streets_first_degree_no_dist_lag_events_fatalities_estimaterho_grid_surface_3000_water_park_street"
# files <- list.files(folder, full.names = TRUE)
#  
# info <- file.info(files)
#  
# old_files <- files[info$mtime < cutoff]
# 
# file.remove(old_files)



# collects one row of CV summary stats per grid model, for the final
# cross-model comparison table
grid_cv_summary <- list()


all_months = c(paste0("0",1:9),10:12)
# all_years = c(2023,2024,2025)
# all_dates= c(paste0(all_years[1], all_months),paste0(all_years[2], all_months),paste0(all_years[3], all_months))
#all_months = c(paste0("0",2:9),10:12)
all_years = c(2024,2025)
all_dates= c(paste0(all_years[1], all_months),paste0(all_years[2], all_months))
#all_years = c(2025)
#all_dates= c(paste0(all_years[1], all_months))
#all_dates = all_dates[1]

quality = T
parameter_grid = lapply(parameter_grid, function(x){x$model$dates_to_run = all_dates; return(x)})

names(parameter_grid)




run_if_exists = T
parameter_grid=parameter_grid["grid_surface_3000_water_park_street_3000_TRUE_grufs_first_FALSE_FALSE_free_Intercept"]

#parameter_grid=parameter_grid["grid_surface_3000_water_TRUE_grufs_first_FALSE_FALSE_free_Intercept"]
#parameter_grid = parameter_grid[grepl("estimaterho",names(parameter_grid))]
#parameter_grid = parameter_grid[names(parameter_grid) != "wostreets_first_degree_no_dist_cov_lead_events_fatalities_estimaterho"]

for (model_name in names(parameter_grid)){
  
  
  print(model_name)
  print("\n")
  
  name_parameter_grid = model_name
  get_parameter_from_grid(parameter_grid,name_parameter_grid)
  
  covariates_list = create_covariates_list()
  model_covariates = covariates_list[[model_covariates_title]]
  
  model_other_name = ""
  #directory for saving all the output

  
  name_of_grid = create_grid_name(add_waterways = grid_add_waterways,
                                  add_nationalparks = grid_add_nationalparks,
                                  add_streets = grid_add_streets,
                                  cell_size = grid_cell_size,
                                  street_size = grid_street_size)
  name_of_grid_clean = gsub(".shp","",name_of_grid)
  
  name_of_final_data = create_final_data_name(name_of_grid,quality)
  
  name_of_final_data_clean = gsub(".shp","",name_of_final_data)
  
  
  output_path = paste0("./05_model/model_",name_parameter_grid)
  dir.create(output_path)
  dir.create(paste0(output_path,"/plots"))
  

  
  path_of_adjacency_matrix = paste0("./data/data_for_prediction/mat_w_mixedtime_",adjacency_name,"_",name_of_grid_clean,".rds")
  
  
  path_of_eigenvalue = paste0("./05_model/eigvalues_mat_w_mixedtime_",path_of_adjacency_matrix,".RData")
  
  
  
 
  
  ##########################################
  
  name_of_grid_file_name = gsub(".shp","",name_of_grid)
  data_file_name  = paste0("./data/data_for_prediction/",name_of_final_data,"/",model_dates_to_run,"_events.RData")
  
  
  if (!any(file.exists(data_file_name))){
    
    
    data_path_to_be_read = paste0("./data/frontline_data_all_mnths_",name_of_final_data,".RData")
    load(data_path_to_be_read)
    
    frontline_data = frontline_data_controle_num_all_previous_time
    frontline_data = frontline_data[order(frontline_data$cell_id),]
    rm(frontline_data_controle_num_all_previous_time)
    
    frontline_data$control_binom = frontline_data$control
    frontline_data$control_binom = ifelse(frontline_data$control_binom ==0.5,0,frontline_data$control_binom)
    
    all_dates = model_dates_to_run
    all_dates =  paste0(all_dates, "01")
    all_dates = as.Date(all_dates,format = "%Y%m%d")
    N = length(unique(frontline_data$cell_id))
    
    for(date in all_dates){
      print(as.Date(date))
      prepare_data_for_prediction(frontline_data,date,N,name_of_grid_file_name)
    }
    
  }
  
  if(!file.exists(path_of_adjacency_matrix)){
    
    message(paste0(path_of_adjacency_matrix," doesnt exist! It is being calcuated now"))
    prepare_adj_matrix_for_prediction(data,
                                      N = length(unique(data$cell_id)),
                                      date = zoo::as.yearmon(model_dates_to_run[1],format = "%Y%m"),
                                      snap = 10,
                                      bol_second_degree_neighbours = ifelse(model_degree_of_neighbour=="first",FALSE,TRUE),
                                      bol_distance = model_bol_distance,
                                      border_distance = model_bol_border,
                                      FUN = dist_in_km,
                                      name_of_grid,
                                      name_of_adjacency = name_of_adjacency)
    
    message("adjacency matris was successfully calculated!")
  }
  
  #n_cores <- detectCores()

  if(model_estimation_strategy=="free"){
    cpp_file <- "./05_model/leroux_with_priors_wo_constraint_all_data_estimate_rho_no_eigenvalues"
  }else if(model_estimation_strategy=="ma"){
    cpp_file <- "./05_model/leroux_with_priors_wo_constraint_all_data_fixed_rho_no_eigenvalues"

    model_names_free = gsub("_ma_","_free_",model_name)
    free_output_path = paste0("./05_model/model_",model_names_free)
    if(!dir.exists(free_output_path)){
      next()
    }
    
    
    source("~/MasterThesis_AOC_DRC/05_model/05a_c_get_moving_average_estimates.R")
    rep_list = get_rep_list(free_output_path,model_dates_to_run)
    
    free_path_save= file.path(free_output_path,"ma_estimates.rds")
    if(file.exists(free_path_save)){
      moving_area_estimates = readRDS(free_path_save)
    }else{
      
      moving_area_estimates = moving_area_estimates(free_path_save,rep_list,model_dates_to_run)
    }
    
  }
  
  
  TMB::compile(paste0(cpp_file,".cpp"))
  

  n_cores = 5
  cluster <- makeCluster(n_cores - 1)
  registerDoParallel(cluster)
  
  clusterEvalQ(cluster, {
    library(TMB)
    library(Matrix)
  })
  
  #1:length(model_dates_to_run)
  foreach(date_idx = 1:length(model_dates_to_run) ,.packages = "Matrix") %dopar%{
    
    date = model_dates_to_run[date_idx]
    
    if(!((!run_if_exists) & (file.exists(paste0(output_path,"/",as.character(date),"_report.RData"))))){
    
    
      print(date)
      print("\n")
      
      data_file_name_one_date  = paste0("./data/data_for_prediction/",name_of_final_data,"/",date,"_events.RData")
      load(data_file_name_one_date)
      
      # Problem ist zwischen 140:148
      # this works
      #rv_1 = c(2534, 3180  ,3974 , 4346  ,6526 , 7550 , 7620 , 7626 , 7728  ,8368, 17419, 17480 ,17513 ,17543 ,17550 ,17564, 17573 ,21669, 28893)
      #rv_1 = c(2534, 3180  ,3974 , 4346  ,6526 , 7550 , 7620 ) this does create the problem
      #rv_1 = c(7626 , 7728  ,8368, 17419, 17480 ,17513 ,17543 )  this also creates the problem
      #rv_1 = c(7626 , 7728  ,8368, 17419, 17480 ,17513 ,17543 ,2534, 3180  ,3974 , 4346  ,6526 , 7550 , 7620 )  # this works
      #rv_1 = c(21669,2534,6526,8368 )# these are the mose far away but we still have the problem
      
      #rv_1 = c(2534, 3180  ,3974 , 4346 , 17419, 17480 ,17513 ,17543 ,17550 ,17564, 17573 ,21669, 28893)# rv_1 of only the ones not in nordkivu # this removes the issue
      # the ones with the highest sum of weights is 17419 and 28893, the max is kinda similar of a ll of them
      rv_1 = c(17419,28893) # removing only those two works. now i just want to try how about removing only the highest sum of w
      #rv_1 = c(17419) # removing only those two works. now i just want to try how about removing only the highest sum of w
      # only removing this also works
      
      
      # 202509, all sum over 7
      # rv_1 = c(17419,18687 ,20484, 20493,21276 ,21339 ,
      #          22031,22037,22770,23007,23591,26658,26718,
      #          27148,28763,28893) removing all of these works ( but i set them 0 not NA)
      # removing from rv_1 all that have a sum over 10
      # rv_1 = c( 20484, 20493 ,21339 ,
      #          22031,23007,23591,26718,
      #          27148,28893) # this is creating the one big cluster solets do it reverse add only all the big ones
      # rv_1 = c(17419,18687 ,21276 ,
      #          22770,26658,
      #          28763) this is also creating one big cluster
      
      # rv_1 = c(17419,18687 ,20484, 20493,21276 ,21339 ,
      #          22031,22037,22770,23007,23591,26658,26718,
      #          27148,28763,28893)# trying to divide all by 2
      #
      # noq trying to remove only the pairs:
      rv_1 = c(2468 ,20493,5538 ,21341 ,5476,5538 ,4343   ,
               4344 ,20774 ,22770,3174  ,28763 ,3218,
               21339  ,7511,7550,5414  ,21187 ,
               5124,29357)#
      
      #data[rv_1,"control_binom"] = NA
      data_mat_w <- readRDS(path_of_adjacency_matrix)
      #data_mat_w[rv_1,] =0#data_mat_w[rv_1,]/2
      #data_mat_w[,rv_1] =0 #data_mat_w[,rv_1]/2
     # k = lapply(rv_1,function(x){data_mat_w[x,data_mat_w[x,]!=0]})
      #k = lapply(rv_1,function(x){sum(data_mat_w[x,])})
      if(model_estimation_strategy=="free"){
        estimate_coefs = list("estimation_strategy" = model_estimation_strategy,
                            "model_rho" =  NULL,
                            "model_tau" =  NULL,
                            "model_betas" = NULL,
                            "model_logit_rho_prior_mean" = model_logit_rho_prior_mean,
                            "model_logit_rho_prior_sd" = model_logit_rho_prior_sd
        )
        estimate_coefs = estimate_coefs[sapply(estimate_coefs,function(x) !is.null(x))]
        
      }else if(model_estimation_strategy=="ma"){
        
        estimate_coefs = list("estimation_strategy" = model_estimation_strategy,
                              "model_rho" =  moving_area_estimates[[date]][["rho"]],
                              "model_tau" = moving_area_estimates[[date]][["rho"]],
                              "model_betas" =  moving_area_estimates[[date]][["betas"]],
                              "model_logit_rho_prior_mean" = NULL,
                              "model_logit_rho_prior_sd" = NULL
        )
        
        estimate_coefs = estimate_coefs[sapply(estimate_coefs,function(x) !is.null(x))]
        
      }
      
      
      run_model_wrapper(data,
                        data_mat_w,
                        model_covariates,
                        cpp_file = cpp_file,
                        estimate_coefs = estimate_coefs,
                        date = date,
                        output_path = output_path,
                        path_of_eigenvalue = path_of_eigenvalue,
                        run_if_exists = run_if_exists)
    
    }

    
    
    
    
  } 
  stopCluster(cl = cluster)

  
  
}







