# share data used in tool...

# load
load("./data/SWFireClimate_data.RData")

# examine
ls.str()

# Write tables to CSV
write.csv(fireClim, "fireClim.csv", row.names = FALSE)
write.csv(mtbsDF, "mtbsDF.csv", row.names = FALSE)

# Write spatial data to GeoJSON
library(sf)
#st_write(perimsCrop, "perimsCrop.geojson", driver = "GeoJSON")

st_write(perimsCrop, "perims.shp")