library(sf)
library(dplyr)

getBounds <- function(path, mdg_code) {
    # get features
    geo_data <- st_read(path, quiet = TRUE)|> 
      st_transform(crs = 4326)
    # if filter
    if (is.null(mdg_code) || !nzchar(mdg_code) || mdg_code == "TOUS") {
      geo_data_filter <- geo_data
    }else{
      geo_data_filter <- geo_data |> 
        filter(dis_code == mdg_code)
    }
    
    # get its bounding box
    bounds <- st_bbox(geo_data_filter)
        
    # Convert bounding box to numeric values
    xmin <- as.numeric(bounds["xmin"])
    ymin <- as.numeric(bounds["ymin"])
    xmax <- as.numeric(bounds["xmax"])
    ymax <- as.numeric(bounds["ymax"])
   
  
  listBounds <- list(
    geo_data = geo_data_filter,
    dis_xmin = xmin,
    dis_ymin = ymin,  
    dis_xmax = xmax,
    dis_ymax = ymax
  )
  
  return(listBounds)
}