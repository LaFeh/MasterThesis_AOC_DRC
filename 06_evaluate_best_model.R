#06 evaluate best model



library(grid)
library(dplyr)

source("./00b_helper_create_grid_name.R")
source("./05_model/05a_b_helper_parameter_grid.R")
source("./04b_a_helper_functions.R")

add_results_to_df <-function(df,files,model_dir,metric){
  
  for ( file in files){
    
    area = readRDS(file.path(model_dir,file))
    date = substring(file,1,6)
    
    
    if(length(area)==0){
      next
    }else{

      df[which(df$date == date & df$dir ==model_dir & df$metric ==metric),"overlap_area"] = area
      
    }
  }
  return(df)
  
}


# ============================================================
# Prepare data
# ============================================================
covariates_list = create_covariates_list()


model_dirs = file.path("~/MasterThesis_AOC_DRC/05_model",paste0("model_",names(parameter_grid)))


all_months = c(paste0("0",1:9),10:12)
all_years = c(2024,2025)
all_dates= c(paste0(all_years[1], all_months),paste0(all_years[2], all_months))
all_dates = all_dates[1:(12+9)]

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

# model_dirs = c(model_dirs,"~/MasterThesis_AOC_DRC/05_model/model_grid_surface_3000_TRUE_grufs_first_FALSE_FALSE_free_Intercept_old",
#                "~/MasterThesis_AOC_DRC/05_model/model_grid_surface_3000_TRUE_ciesin_first_FALSE_FALSE_free_Intercept_old")

metric1 = c("dice_coef","recall","precision")
metric2 = c("_pure","_contested","_unconstested","_concave_hull")
metrics = expand.grid(metric1,metric2)
metrics=paste0(metrics$Var1,metrics$Var2)

df_overlap = expand.grid(model_dirs,all_dates,metrics)
colnames(df_overlap) = c("dir","date","metric")
df_overlap$overlap_area = NA

model_dirs_names = setNames(model_dirs,seq_along(model_dirs))

df_overlap$dir_num = names(model_dirs_names[df_overlap[,"dir"]])


for(model_dir in model_dirs){
  
  all_files = list.files(file.path(model_dir))
  
  
  for (m in metrics){
    
    m_re = paste0(m,".rds")
    overlap_files = all_files[grepl(m_re,all_files)]
    df_overlap = add_results_to_df(df_overlap,overlap_files,model_dir,m)
  }
}
  
  

#### overlap with contested


df_overlap%>%filter(metric=="dice_coef_pure")%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)

ggplot2::ggplot(df_overlap%>%filter(metric=="dice_coef_pure")) +
  ggplot2::geom_line(
        ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title ="dice pure")



ggplot2::ggplot(df_overlap%>%filter(metric=="dice_coef")) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title ="dice with contested areas")


ggplot2::ggplot(df_overlap%>%filter(metric=="dice_coef_unconstested")) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title ="dice uncontested")


unique(df_overlap[,c("dir","dir_num")])


ggplot2::ggplot(df_overlap%>%filter(metric=="recall_pure")) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
    )+labs(title ="recall pure")

df_overlap%>%filter(metric=="recall_pure")%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)


ggplot2::ggplot(df_overlap%>%filter(metric=="precision_pure")) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title ="precision pure")


df_overlap%>%filter(metric=="precision_pure")%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)


###############
# contested ###
###############

name = "dice_coef_pure"
df_overlap%>%filter(metric==name)%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)

ggplot2::ggplot(df_overlap%>%filter(metric==name)) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title =name)


name = "recall"
ggplot2::ggplot(df_overlap%>%filter(metric==name)) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title =name)
df_overlap%>%filter(metric==name)%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)


name = "precision"
ggplot2::ggplot(df_overlap%>%filter(metric==name)) +
  ggplot2::geom_line(
    ggplot2::aes(
      x = date,
      y = overlap_area,
      group = dir_num,
      color = dir_num
    )
  )+labs(title =name)
df_overlap%>%filter(metric==name)%>%group_by(dir,dir_num)%>%summarise(mn_overlap_area = mean(overlap_area,na.rm =T))%>%arrange(mn_overlap_area)



unique(df_overlap[,c("dir","dir_num")])

