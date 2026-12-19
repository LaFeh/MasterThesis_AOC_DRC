# evaluate based on ipis map:

get_ipis_map <- function(date) {
  
  year <- substr(date, 1, 4)
  month <- substr(date, 5, 6)
  
  month_names <- c(
    "01" = "jan", "02" = "feb", "03" = "mar",
    "04" = "apr", "05" = "may", "06" = "june",
    "07" = "july", "08" = "aug", "09" = "sep",
    "10" = "oct", "11" = "nov", "12" = "dec"
  )
  
  file <- paste0(
    "./data/IPIS_maps/", year, "/",
    year, "_", month, "_", month_names[month],
    "_M23_aoi_ipis.gpkg"
  )
  
  if (file.exists(file)) {
    read_sf(file)
  } else {
    NULL
  }
}

create_ggplot<- function(geo_data,geo_surface,ipis,file_path){
  
  library(ggplot2)
  plot <- ggplot2::ggplot() +
    ggplot2::geom_sf(
      data = st_as_sf(geo_data),
      fill = NA,
      color = "grey",
      linewidth = 0.01,
      alpha = 0.5
    ) +
    ggplot2::geom_sf(
      data = st_as_sf(geo_surface),
      fill = "blue",
      alpha = 0.5
    ) +
    ggplot2::geom_sf(
      data = st_as_sf(ipis),
      fill = "red",
      alpha = 0.5
    ) +
    ggplot2::theme_minimal()
  
  
  ggplot2::ggsave(
    filename = file_path,
    plot
  )
  
}
dice_coefficient<- function(area_overlap,x_area,y_area){
  
  # overlap = st_intersection(st_simplify(x),st_simplify(y))
  # area_overlap = st_area(overlap)
  # 
  # x_area = st_area(x)
  # y_area = st_area(y)
   
  percentage_overlap = area_overlap*2/(x_area+y_area)*100
  
  return(percentage_overlap)
}

precision<- function(area_overlap,x_area){
  
  # overlap = st_intersection(st_simplify(x),st_simplify(ipis))
  # area_overlap = st_area(overlap)
  # 
  # x_area = st_area(x)
  
  percentage_overlap = area_overlap/(x_area)*100
  
  return(percentage_overlap)
}

recall<- function(area_overlap,ipis_area){
  
  # overlap = st_intersection(st_simplify(x),st_simplify(ipis))
  # area_overlap = st_area(overlap)
  # 
  # ipis_area = st_area(ipis)
  
  percentage_overlap = area_overlap/(ipis_area)*100
  
  return(percentage_overlap)
}

#library(Matrix)
#library(grid)
library(png)
library(dplyr)
library(ggplot2)
#library(patchwork)
library(geos)

source("./00b_helper_create_grid_name.R")
source("./05_model/05a_a_helper_run_model.R")
source("./05_model/05a_b_helper_parameter_grid.R")
source("./04b_a_helper_functions.R")


# ============================================================
# Prepare data
# ============================================================

covariates_list = create_covariates_list()

cell_size = 3000 
gridname1 <- create_grid_name(
  add_streets = T,
  add_nationalparks = T,
  add_waterways = T,
  street_size = 6000,
  cell_size = cell_size
)

gridname1 <- create_grid_name(
  add_streets = F,
  add_nationalparks =F,
  add_waterways = T,
  street_size = "",
  cell_size = cell_size
)

gridname2 <- create_grid_name(
  add_streets = F,
  add_nationalparks =T,
  add_waterways = F,
  street_size = "",
  cell_size = cell_size
)
gridname3 <- create_grid_name(
  add_streets = T,
  add_nationalparks =T,
  add_waterways = F,
  street_size = "",
  cell_size = cell_size
)

gridname4 <- create_grid_name(
  add_streets = T,
  add_nationalparks = T,
  add_waterways = T,
  street_size = 3000,
  cell_size = cell_size
)

gridname_vec =c(gridname1,gridname2,gridname3)#,gridname4)
gridname_vec =c(gridname1)

quality = T

final_gridname_vec1 = sapply(gridname_vec,function(x) create_final_data_name(x,quality))
final_gridname_vec = c(final_gridname_vec1)

all_months = c(paste0("0",1:9),10:12)
all_years = c(2024,2025)
all_dates= c(paste0(all_years[1], all_months),paste0(all_years[2], all_months))


run_if_exists = T


for(final_gridname in final_gridname_vec){
  
  

  bol_model = sapply(parameter_grid,function(x) {x$final_data_name==final_gridname})
  model_dir = parameter_grid[which(bol_model)]
  
  model_dirs <- paste0(
    "~/MasterThesis_AOC_DRC/05_model/model_",
    names(model_dir)
  )


  all_months = c(paste0("0",1:9),10:12)
  all_years = c(2024,2025)
  all_dates= c(paste0(all_years[1], all_months),paste0(all_years[2], all_months))
  datex = all_dates[1]

  
  # ============================================================
  # Find existing model directories
  # ============================================================
  
  files <- paste0(
    "~/MasterThesis_AOC_DRC/05_model/",
    list.files("~/MasterThesis_AOC_DRC/05_model")
  )
  
  
  model_dirs <- model_dirs[
    which(model_dirs %in% files)
  ]
  
  
  library(future)
  library(future.apply)
  
  data_date_df = data.frame(date=all_dates)
  data_date_df$data_geom = NA
  data_date_df$unioned_data_geom = NA

  #load(paste0("./data/data_for_prediction/",model_dir[[1]]$final_data_name,"/",datex,"_events.RData"))

  parameter_grid["grid_surface_3000_water_TRUE_grufs_first_FALSE_FALSE_ma_Intercept"] = NULL
  
  params_grid_valid = names(parameter_grid)[sapply(parameter_grid,function(x) any(grepl(x,model_dirs)))]

  estimation_strategies = sapply(parameter_grid[params_grid_valid],function(x) x$model$estimation_strategy)
  
  model_idx = 1:length(params_grid_valid)
  
  jobs <- expand.grid(
    model_name = params_grid_valid,
    date = all_dates,
    stringsAsFactors = FALSE
  )
  
  jobs$model_idx = rep(model_idx,nrow(jobs)/length(model_idx))
  jobs$estimation_strategies = rep(estimation_strategies,nrow(jobs)/length(estimation_strategies))
  
  if(!run_if_exists){
    
    jobs$path = file.path(".","05_model",paste0("model_",jobs$model_name),paste0(jobs$date,"_dice_coef.rds"))
    jobs$exists = file.exists(jobs$path)
    jobs = jobs[which(!jobs$exists),]
  }

  #jobs = jobs[jobs$date =="202409",]
  #jobs = jobs[jobs$model_name =="grid_surface_3000_water_park_street_3000_TRUE_grufs_first_FALSE_FALSE_free_lead_civilians",]
  
  load(paste0("./data/data_for_prediction/grid_surface_3000_TRUE/202401_events.RData"))
  data_subset <- data[data$name == "Nord-Kivu", ]
  unioned_data <- st_union(data)
  total_boundary <- st_boundary(
    unioned_data
  )
  unioned_lakes <- st_union(
    data[
      data$surface == "water" &
        data$fclass == "water",
    ]
  )
  

  
  # Number of workers
  # Use parallelly::availableCores() - 1 if you want to leave one core free
  n_workers <- 14 #max(1, parallelly::availableCores() - 1)
  
  plan(multisession, workers = n_workers)
  #plan(sequential)

  results <- future_lapply(
    seq_len(nrow(jobs)),
    function(i) {
      
      model_idx <- jobs$model_idx[i]
      date <- jobs$date[i]
      
      estimation_strategy =  jobs$estimation_strategies[i]
      
      
      model_name <- jobs$model_name[i]
      
      model_dir <- model_dirs[model_idx]
      
      if (model_name == "streets_first_degree_no_dist_noIntercept_estimaterho") {
        next
      }
      
      
      message(
        "Starting: worker=", Sys.getpid(),
        " | model=", model_name,
        " | date=", date
      )
      

      

      load(paste0("./data/data_for_prediction/",final_gridname,"/",date,"_events.RData"))
      

      # --------------------------------------------------
      # Construct design matrix
      # --------------------------------------------------
      
      covariates_title <- parameter_grid[[model_name]]$model$covariates_title
      
      X <- model.matrix(
        as.formula(covariates_list[[covariates_title]]),
        data
      )
      
      if(estimation_strategy =="ma"){
        
        load(
          paste0(model_dir, "/", date, "_report_vals.RData"),
          envir = environment()
        )
        
        data$phi_w <-report_vals$phi
        data$phi_w_plogis <- plogis(report_vals$phi)
        
        betas <- report_vals$betas
        
        if (length(betas) > 1) {
          
          betas_minus_intercept <- betas[2:length(betas)]
          X_minus_intercept <- X[, -1, drop = FALSE]
          
          data$risk <- plogis(
            X_minus_intercept %*% as.vector(betas_minus_intercept) +
              data$phi_w
          )
          
          
        } else {
          
          data$risk <- plogis(data$phi_w)
          data$p_w <- data$risk
          
        }
        
        data$phi_mean <- as.numeric(plogis(report_vals$phi))
        
        
      }else if (estimation_strategy=="free"){
        
        
        # --------------------------------------------------
        # Load model results
        # --------------------------------------------------
        if(file.exists(paste0(model_dir, "/", date, "_report.RData"))){
          load(
            paste0(model_dir, "/", date, "_report.RData")
          )
        }else{
          return(NULL)
        }
        
        load(
          paste0(model_dir, "/", date, "_report_vals.RData"),
          envir = environment()
        )
        
        
        data$phi_w <- rep$par.random
        data$phi_w_plogis <- plogis(rep$par.random)
        
        betas <- rep$par.fixed[names(rep$par.fixed) == "beta"]
  
        
        if (length(betas) > 1) {
          
          betas_minus_intercept <- betas[2:length(betas)]
          X_minus_intercept <- X[, -1, drop = FALSE]
          
          data$risk <- plogis(
            X_minus_intercept %*% as.vector(betas_minus_intercept) +
              data$phi_w
          )
          
          
        } else {
          
          data$risk <- plogis(data$phi_w)
          data$p_w <- data$risk
          
        }
        
        data$phi_mean <- as.numeric(plogis(report_vals$phi))
      }
      
      
      
      # --------------------------------------------------
      # Find risky cells
      # --------------------------------------------------
      
      risky_cells <- data[
        data$risk > mean(data$risk, na.rm = TRUE),
      ]
      
      # --------------------------------------------------
      # Prepare comparison area
      # --------------------------------------------------
      print("here")
      
      tolerance <- cell_size
      
      buffered_cells <- st_buffer(
        risky_cells,
        tolerance
      )
      
      parts <- st_union(buffered_cells) |>
        st_cast("MULTIPOLYGON")|>
        st_cast("POLYGON") |>
        st_as_sf()
      
      parts$cluster_id <- seq_len(nrow(parts))
      
      # Tag each original cell with the cluster polygon
      risky_cells$cluster_id <- st_join(
        st_centroid(risky_cells),
        parts,
        join = st_intersects
      )$cluster_id
      
      # Union original geometries by cluster
      clusters <- risky_cells |>
        group_by(cluster_id) |>
        summarise(
          geometry = st_union(geometry),
          n_cells = n(),
          .groups = "drop"
        )
      
      clusters$area <- units::drop_units(
        st_area(clusters)
      )
      
      aoc <- clusters[
        clusters$area == max(clusters$area),
      ]
      
      aoc_wo_holes <- nngeo::st_remove_holes(aoc)
      print("here2")
      # --------------------------------------------------
      # Prepare boundary
      # --------------------------------------------------


      bounding_box_aoc <- st_bbox(
        aoc_wo_holes
      )

      cropped_boundary <- st_crop(
        total_boundary,
        bounding_box_aoc
      )

      buffered_cropped_boundary <- st_buffer(
        cropped_boundary,
        1
      )

      aoc_and_boundary <- st_union(
        buffered_cropped_boundary,
        aoc
      )

      aoc_without_holes <- nngeo::st_remove_holes(
        aoc_and_boundary
      )
      
      # --------------------------------------------------
      # Remove lakes
      # --------------------------------------------------
      print("here3")

      unioned_lakes_boundary <- st_union(
        unioned_lakes,
        buffered_cropped_boundary
      )
      
      print("here3.1")
      aoc_without_holes <- st_difference(
        aoc_without_holes,
        unioned_lakes_boundary
      )
      
      aoc_wo_holes <- st_difference(
        aoc_wo_holes,
        unioned_lakes_boundary
      )
      print("here3.2")

      aoc <- st_difference(
        aoc,
        unioned_lakes_boundary
      )
      
      # Remove empty geometries
      aoc <- aoc[!st_is_empty(aoc), ]
      
      # Filter by area
      aoc = aoc[units::drop_units(st_area(aoc)) > 10,]
      
      print("here4")
      aoc <- aoc|> st_union()
      
      aoc_concave_hull <- tryCatch({
        
        aoc2 <- aoc |> nngeo::st_remove_holes()
        
        aoc2 <- aoc2[units::drop_units(st_area(aoc2)) > 10, ]
        
        table(sf::st_geometry_type(aoc2), useNA = "always")
        
        aoc_concave_hull <- aoc2 |>
          st_union() |>
          geos::geos_concave_hull_of_polygons(
            ratio = .1,
            allow_holes = FALSE,
            is_tight = FALSE
          ) |>
          st_as_sfc()
        
        return(aoc_concave_hull)
        
      }, error = function(e1) {
        
        tryCatch({
          
          aoc3 <- aoc |>
            st_cast("MULTIPOLYGON") |>
            st_cast("POLYGON")
          
          aoc3 <- aoc3[units::drop_units(st_area(aoc3)) > 10, ]
          
          concave_hull <- st_concave_hull(
            st_union(aoc3),
            ratio = .1,
            allow_holes = FALSE
          )
          
          combination <- st_union(concave_hull, aoc3)
          
          aoc_concave_hull <- combination |>
            nngeo::st_remove_holes() |>
            st_boundary() |>
            st_union() |>
            st_polygonize() |>
            st_union() |>
            st_collection_extract("POLYGON") |>
            st_union()
          
          return(aoc_concave_hull)
          
        }, error = function(e2) {
          stop("Both methods failed. First: ", conditionMessage(e1),
               " | Fallback: ", conditionMessage(e2))
        })
      })

      
      # --------------------------------------------------
      # IPIS map
      # --------------------------------------------------
      
      ipis_map <- get_ipis_map(date)
      print("here5")
      if("contested" %in% colnames(ipis_map)){
        if(date =="202511"){
          ipis_map_uncontested = st_make_valid(ipis_map[which(!(is.na(ipis_map$contested)| ipis_map$contested==0)),])
        }else{
          
          ipis_map_uncontested = st_make_valid(ipis_map[which(is.na(ipis_map$contested)| ipis_map$contested==0),])
        }
      }else{
        ipis_map_uncontested = st_make_valid(ipis_map)
      }
      
      ipis_map_contested <- st_transform(
        st_union(st_make_valid(ipis_map)),
        st_crs(data)
      )
      
      ipis_map_uncontested <- st_transform(
        st_union(ipis_map_uncontested),
        st_crs(data)
      )
      
      
      
      tryCatch({
        
        
        
        overlap = st_intersection(st_simplify(aoc_without_holes),st_simplify(ipis_map_contested))
        area_overlap = st_area(overlap)
        
        overlap_pure = st_intersection(st_simplify(aoc),st_simplify(ipis_map_uncontested))
        area_overlap_pure = st_area(overlap_pure)
        
        overlap_uncontested = st_intersection(st_simplify(aoc_wo_holes),st_simplify(ipis_map_uncontested))
        area_overlap_uncontested = st_area(overlap_uncontested)
        
        overlap_concave_hull = st_intersection(st_simplify(aoc_concave_hull),st_simplify(ipis_map_contested))
        area_overlap_concave_hull = st_area(overlap_concave_hull)
        
        prediction_area_pure = st_area(aoc)
        prediction_area = st_area(aoc_without_holes)
        prediction_area_uncontested = st_area(aoc_wo_holes)
        prediction_area_concave_hull = st_area(aoc_concave_hull)
        
        ipis_area_contested = st_area(ipis_map_contested)
        ipis_area_uncontested = st_area(ipis_map_uncontested)
        
        dice_coefficient_pure <-
          dice_coefficient(
            area_overlap_pure,
            ipis_area_uncontested,
            prediction_area_pure
          )
        
        dice_coefficient_contested <-
          dice_coefficient(
            area_overlap,
            ipis_area_contested,
            prediction_area
          )
        
        dice_coefficient_uncontested <-
          dice_coefficient(
            area_overlap_uncontested,
            ipis_area_uncontested,
            prediction_area_uncontested
          )
        
        dice_coefficient_concave_hull <-
          dice_coefficient(
            area_overlap_concave_hull,
            ipis_area_contested,
            prediction_area_concave_hull
          )

        saveRDS(dice_coefficient_pure, file = file.path(model_dir,paste0(date,"_dice_coef_pure.rds")))
        saveRDS(dice_coefficient_contested, file = file.path(model_dir,paste0(date,"_dice_coef_contested.rds")))
        saveRDS(dice_coefficient_uncontested, file = file.path(model_dir,paste0(date,"_dice_coef_unconstested.rds")))
        saveRDS(dice_coefficient_concave_hull, file = file.path(model_dir,paste0(date,"_dice_coef_concave_hull.rds")))
        
        # precision
        
        precision_pure <-
          precision(
            area_overlap_pure,
            prediction_area_pure
          )
        
        precision_contested <-
          precision(
            area_overlap,
            prediction_area
          )
        
        precision_uncontested <-
          precision(
            area_overlap_uncontested,
            prediction_area_uncontested
            
          )
        
        precision_concave_hull <-
          precision(
            area_overlap_concave_hull,
            prediction_area_concave_hull
          )
        
        saveRDS(precision_pure, file = file.path(model_dir,paste0(date,"_precision_pure.rds")))
        saveRDS(precision_contested, file = file.path(model_dir,paste0(date,"_precision.rds")))
        saveRDS(precision_uncontested, file = file.path(model_dir,paste0(date,"_precision_unconstested.rds")))
        saveRDS(precision_concave_hull, file = file.path(model_dir,paste0(date,"_precision_concave_hull.rds")))
        
        # recall
        
        recall_pure <-
          recall(
            area_overlap_pure,
            ipis_area_uncontested
          )
        
        recall_contested <-
          recall(
            area_overlap,
            ipis_area_contested
          )
        
        recall_uncontested <-
          recall(
            area_overlap_uncontested,
            ipis_area_uncontested
          )
        
        recall_concave_hull <-
          recall(
            area_overlap_concave_hull,
            ipis_area_contested
          )
        
        saveRDS(recall_pure, file = file.path(model_dir,paste0(date,"_recall_pure.rds")))
        saveRDS(recall_contested, file = file.path(model_dir,paste0(date,"_recall.rds")))
        saveRDS(recall_uncontested, file = file.path(model_dir,paste0(date,"_recall_unconstested.rds")))
        saveRDS(recall_concave_hull, file = file.path(model_dir,paste0(date,"_recall_concave_hull.rds")))
        
        
        # -----------------------------------------------------
        # ipis plot pure
        # -----------------------------------------------------

        plot_name =paste0(date,"_ipis_aoc_pure.png")
        file_path = file.path( model_dir,"plots", plot_name)
        create_ggplot(data_subset,aoc,ipis_map_uncontested,file_path)
        
        # --------------------------------------------------
        # IPIS + AOC  plot Contested
        # --------------------------------------------------
        
        plot_name =paste0(date,"_ipis_aoc_contested.png")
        file_path = file.path( model_dir,"plots", plot_name)
        create_ggplot(data_subset,aoc_without_holes,ipis_map_contested,file_path)
        
        # --------------------------------------------------
        # IPIS + AOC plot UNCONTESTED
        # --------------------------------------------------
        
        plot_name =paste0(date,"_ipis_aoc_uncontested.png")
        file_path = file.path( model_dir,"plots", plot_name)
        create_ggplot(data_subset,aoc_wo_holes,ipis_map_uncontested,file_path)
        
        
        # --------------------------------------------------
        # IPIS + AOC PLOT CONCAVE HULL
        # --------------------------------------------------
        
        plot_name =paste0(date,"_ipis_aoc_concave_hull.png")
        file_path = file.path( model_dir,"plots", plot_name)
        create_ggplot(data_subset,aoc_concave_hull,ipis_map_contested,file_path)
        
      }, error = function(e) {
        message("Could not calculate area ", model_dir,"\n",date, ": ", e$message)
        next
      })
    },
    future.seed = TRUE
  )
  
  
  # Return to sequential execution afterwards
  plan(sequential)
  
  
}

