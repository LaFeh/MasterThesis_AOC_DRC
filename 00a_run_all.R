#detach("package:here", unload = TRUE)
setwd("~/MasterThesis_AOC_DRC")
library(here)
here::here()

do_preparational_calculations = F
add_streets_preparation =F
# settings for grid

add_streets = T
add_nationalparks = T
add_waterways = T

cell_size     <- 3000
street_size = 3000

quality = T
if(quality){
  poor_quality = F
  outlier =F
}




source("./00b_helper_create_grid_name.R")
name_of_grid = create_grid_name(add_waterways = add_waterways,
                 add_nationalparks = add_nationalparks,
                 add_streets = add_streets,
                 cell_size = cell_size,
                 street_size)

name_of_final_data = create_final_data_name(name_of_grid,quality)

adjacency_params = list(adj_traveltime = "grufs",
                        adj_border = F,
                        adj_distance = F,
                        adj_neighbour_degree = "first")

name_of_adjacency <- do.call(
  create_adjacency_name,
  adjacency_params
)



# ============================================================
# 1. IMPLEMENT SETTINGS
# ============================================================


######## preparational calculations ##############


if(do_preparational_calculations){
  
  source("./00_01_create_base_provinces.R")
  source("./00_02_travelspeed_remove_streams.R")
}

if(add_streets_preparation){
  source("./00_03_prepare_street_data.R")
  create_street_splitted(target_length = 3000)
}

#############################################
##      make base grid calculations       ###
#############################################

rm(list = setdiff(ls(), c("name_of_grid",
                          "add_nationalparks",
                          "add_waterways",
                          "add_streets",
                          "cell_size","quality_strict","poor_quality",
                          "name_of_adjacency","adjacency_params",
                          "name_of_final_data","quality")))


gc()
source("./01_create_data.R")
rm(list = setdiff(ls(), c("name_of_grid","cell_size","quality","poor_quality",
                          "name_of_adjacency","adjacency_params","name_of_final_data")))
gc()

# source("./01a_prepare_settlements.R")
# rm(list = setdiff(ls(), "name_of_grid"))
# gc()

source("./01b_prepare_travelspeed.R")
rm(list = setdiff(ls(),c("name_of_grid","cell_size","quality","poor_quality",
                         "name_of_adjacency","adjacency_params","name_of_final_data")))
gc()

# source("./01c_prepare_distance_to_rwa.R")
# rm(list = setdiff(ls(), c("name_of_grid","cell_size","quality")))
# gc()

source("./01e_prepare_acled.R")
rm(list = setdiff(ls(), c("name_of_grid","cell_size","quality","poor_quality",
                          "name_of_adjacency","adjacency_params","name_of_final_data")))
gc()
# source("./01f_prepare_rain.R")
# rm(list = ls())
# gc()

source("./02_combine_data.R")
rm(list = setdiff(ls(), c("name_of_grid","quality","poor_quality",
                          "name_of_adjacency","adjacency_params","name_of_final_data")))
gc()

source("./04b_create_data_to_predict_all_months.R")
rm(list = ls())
gc()


