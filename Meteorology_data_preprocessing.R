library(raster)

test_brick <- brick("data/meteorology/tas_hadukgrid_uk_1km_mon_200001-200012.nc")
proj4string(test_brick) <- CRS("+init=EPSG:27700")
plot(test_brick)
writeRaster(test_brick, "inter_data/Meteorology/test_sample.tif", format = "GTiff", overwrite = TRUE)

years_covered <- c(
  2000,
  2007,
  2015,
  2017:2024
)

