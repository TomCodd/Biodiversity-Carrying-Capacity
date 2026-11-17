# Testing to see how it works on a single square

library(sf)
library(raster)

# Reads in a subsetted, buffered shapefile, prepared in script "Squares_shapefile_preprocessing.R"
BBS_Survey_Squares <- read_sf("inter_data/survey_squares/SurvSq_GB_500m.shp")

# Reads in a simplified raster, prepared in script "Raster_preprocessing.R"
Land_Cover_2017 <- raster("inter_data/land_cover/2017_land_cover_simplified.tif", package = "raster")

# Creates a test shapefile to experiment with. 1 is the scilly isles, which is problematic - trying 1000
test_shapefile <- BBS_Survey_Squares[1000,]

# First, crop the raster down to the extent
clipped_raster <- crop(Land_Cover_2017, test_shapefile)

# Then, mask to the extent. Cropping alone does not reproduce the curved edge of the boundary on the .shp
clipped_raster_2 <- mask(clipped_raster, test_shapefile)

# Can convert rasters to df, then table
testing_unlist <- as.data.frame(table(as.data.frame(clipped_raster_2)))

# Then rename to make the code work better
names(testing_unlist) <- c("Class", "Freq")

# Then can do maths
pixel_total <- sum(testing_unlist$Freq)




writeRaster(clipped_raster_2, "inter_data/land_cover/test_2.tif", format = "GTiff", overwrite = TRUE)


clipped_raster$X2017_land_cover_simplified




