
# First the raster dataset needs to be collapsed into 7 classes - Woodland, Wetland, Grassland, Cropland, Urban, Water, and Barren. 
# Initial research will use the 2017 and 2024 data, so I will process those.

# The CEH data classification uses 21 different classes. must group them accordingly, through the creation of a translation 
# matrix for the raster::reclassify function. Each row covers the old value, followed by the new. This matrix is valid for 2017 and 
# 2024 at least


conversion_matrix <- matrix(
  c(
    1, 1, # Broadleaved woodland to Woodland
    2, 1, # Coniferous woodland to Woodland
    3, 4, # Arable and Horticulture to Cropland
    4, 3, # Improved Grassland to Grassland
    5, 3, # Neutral Grassland to Grassland
    6, 3, # Calcareous Grassland to Grassland
    7, 3, # Acid Grassland to Grassland
    8, 2, # Fen, Marsh and Swamp to Wetland
    9, 3, # Heather to Grassland
    10, 3, # Heather grassland to Grassland
    11, 2, # Bog to Wetland
    12, 7, # Inland Rock to Barren
    13, 6, # Saltwater to Water
    14, 6, # Freshwater to Water
    15, 7, # Supralittoral Rock to Barren
    16, 7, # Supralittoral Sediment to Barren
    17, 7, # Littoral Rock to Barren
    18, 7, # Littoral sediment to Barren
    19, 2, # Saltmarsh to Wetland
    20, 5, # Urban to Urban
    21, 5 # Suburban to Urban
  ),
  ncol = 2,
  byrow = TRUE
)

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2017_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2017 <- raster("data/Land_Cover/lcm-2017-25m_6513789/gb2017lcm25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2017 <- reclassify(data_2017, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2017, "inter_data/land_cover/2017_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # Then removes the files to clean up after itself
  rm(data_2017)
  rm(reclassified_2017)
}


# And the same occurs for 2024

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2024_land_cover_simplified.tif")){

  library(raster)

  # First the original raster data is read in
  data_2024 <- raster("data/Land_Cover/lcm-2024-25m_6513796/gblcm2024_25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2024 <- reclassify(data_2024, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2024, "inter_data/land_cover/2024_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # Then removes the files to clean up after itself
  rm(data_2024)
  rm(reclassified_2024)
}


# And then removes the conversion matrix to clean up
rm(conversion_matrix)
