load("~/MasterThesis_AOC_DRC/data/data_for_prediction/grid_surface_3000_water_TRUE/202509_events.RData")
data09 = data
load("~/MasterThesis_AOC_DRC/data/data_for_prediction/grid_surface_3000_water_TRUE/202501_events.RData")
data01 = data

load("~/MasterThesis_AOC_DRC/data/data_for_prediction/grid_surface_3000_water_TRUE/202408_events.RData")
data2408 = data

load("~/MasterThesis_AOC_DRC/data/data_for_prediction/grid_surface_3000_water_TRUE/202501_events.RData")
data2501 = data

load("~/MasterThesis_AOC_DRC/data/data_for_prediction/grid_surface_3000_water_TRUE/202502_events.RData")
data2502 = data



mat_w <- readRDS("~/MasterThesis_AOC_DRC/data/data_for_prediction/mat_w_mixedtime_grufs_first_FALSE_FALSE_grid_surface_3000_water.rds")


k = which(!which(data09$control_binom ==1) %in% which(data01$control_binom ==1))
k = which(data09$control_binom ==1)[k]

k = which(!which(data2502$control_binom ==1) %in% which(data01$control_binom ==1))
k = which(data2502$control_binom ==1)[k]
#id = which(data09$control_binom ==1)[k]
h = sapply(k, function(x) {sum(mat_w[x,])})
h = sapply(k, function(x) {sum(mat_w[x,]!=0)})
h = sapply(k, function(x) {mean(mat_w[x,mat_w[x,]!=0])})
k[which(h>=7)]







ids = which(data2408$ontrol_binom ==1)
h = sapply(ids, function(x) {sum(mat_w[x,])})

ids = which(data2501$control_binom ==1)
h = sapply(ids, function(x) {sum(mat_w[x,])})


ids = which(data2502$control_binom ==1)
h = sapply(ids, function(x) {sum(mat_w[x,])})




x = which(data$control_binom ==1)
k = sapply(x,function(x1) {sum(data_mat_w[x1,])})
x[which(k>=10)]    



x = which(data$control_binom ==1)
k = sapply(x,function(x1) {sum(mat_w[x1,])})
data$test = 0
data[k[which(h>=10)],"test"] =1 




# Transform to WGS84
data = data09
data_map <- st_transform(data, crs = 4326)

data_map$test = 0
data_map[k,"test"] =h 

# Calculate label positions
labels <- st_point_on_surface(data_map)

pal <- colorNumeric(
  palette = "YlOrRd",
  domain = c(0,h),
  na.color = "transparent"
)


library(leaflet)

# Create map
leaflet() %>%
  addTiles() %>%
  addPolygons(
    data = data_map[which(data_map$control_binom ==1),],
    fillColor = ~pal(test),
    fillOpacity = 1,
    weight = 1
  )



leaflet() %>%
  addTiles() %>%
  addPolygons(
    data = data_map[which(data_map$name =="Nord-Kivu"),],
    fillColor = ~mix_time_mean_grufs,
    fillOpacity = 0.7,
    weight = 1
  )



data_kivu <- data_map[which(data_map$name == "Nord-Kivu"),]

pal <- colorNumeric(
  palette = "YlOrRd",
  domain = data_kivu$mix_time_mean_grufs,
  na.color = "transparent"
)

leaflet() %>%
  addTiles() %>%
  addPolygons(
    data = data_kivu,
    fillColor = ~pal(mix_time_mean_grufs),
    fillOpacity = 0.7,
    color = "white",
    weight = 1
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = data_kivu$mix_time_mean_grufs,
    title = "Mix time mean"
  )




data_kivu <- grid[which(grid$name == "Nord-Kivu"|grid$surface=="water"),]

pal <- colorNumeric(
  palette = "YlOrRd",
  domain = data_kivu$lg_mix_time_mean_grufs,
  na.color = "transparent"
)

leaflet() %>%
  addTiles() %>%
  addPolygons(
    data = data_kivu,
    fillColor = ~pal(lg_mix_time_mean_grufs),
    fillOpacity = 1,
    color = "white",
    weight = 0
  ) %>%
  addLegend(
    position = "bottomright",
    pal = pal,
    values = data_kivu$lg_mix_time_mean_grufs,
    title = "Mix time mean"
  )




wt = which(data$surface=="water")
mean(mat_w[wt,])
max(mat_w[wt,])
min(mat_w[wt,])
wt = which(data$surface!="water")
mean(mat_w[wt,])
max(mat_w[wt,])
min(mat_w[wt,])
