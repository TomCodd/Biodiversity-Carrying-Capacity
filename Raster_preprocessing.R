
# Process Description ----

# First the raster dataset needs to be collapsed into 7 classes - Woodland, Wetland, Grassland, Cropland, Urban, Water, and Barren. 
# Initial research will use the 2017 and 2024 data, so I will process those.

# Originally (2000), the CEH data used 27 different classes. This will be the basis for the first conversion matrix. This is based 
# on the band values (27 in total, from 0 to 221 in different steps) and linking that to the subclass on page 3 of 
# "lcm2000_raster_dataset_details.pdf"

# Questions: I'm unsure about 43 -> 4. It is arable, and might fall under crop, but the key land cover is grass. However, I think 
# later iterations have it as crop, so I shall keep it as crop.

# Conversion Matricies ----

message("Starting Raster pre-processing")
message("Creating simplification matricies")

conversion_matrix_2000 <- matrix(
  c(
    0, 6, # Ocean to Water
    11, 1, # Broadleaved woodland to Woodland
    21, 1, # Coniferous woodland to Woodland
    41, 4, # Arable cereals to Cropland
    42, 4, # Arable horticulture to Cropland (carrots, beans, potatoes, etc)
    43, 4, # Arable, non-rotational (orchard, setaside, arable grass) to Cropland
    51, 3, # Improved Grassland to Grassland
    52, 3, # Setaside Grassland to Grassland
    61, 3, # Neutral Grassland to Grassland
    71, 3, # Calcareous Grassland to Grassland
    81, 3, # Acid Grassland to Grassland
    91, 3, # Bracken to Grassland
    101, 3, # dense dwarf shrub heath to Grassland
    102, 3, # open dwarf shrub heath to Grassland
    111, 2, # Fen, Marsh and Swamp to Wetland
    121, 2, # Bog to Wetland
    131, 6, # standing open water to Water
    151, 3, # Montane to Grassland (https://www.rspb.org.uk/birds-and-wildlife/uplands/a-guide-to-upland-habitats)
    161, 7, # Inland bare rock to Barren
    171, 5, # Suburban / rural developed to Urban
    172, 5, # Continuous Urban to Urban
    181, 7, # Supralittoral Rock to Barren
    191, 7, # Supralittoral Sediment to Barren
    201, 7, # Littoral Rock to Barren
    211, 7, # Littoral sediment to Barren
    212, 2, # Saltmarsh to Wetland
    221, 6 # Sea/Estuary to Water
  ),
  ncol = 2,
  byrow = TRUE
)


# The CEH data classification uses 23 different classes in 2007. The key is in the "LCM2007_Dataset_Documentation.pdf" file, page 16. 
# This conversion key converts the key to the 7 simplified classes we are using for our analysis.

conversion_matrix_2007 <- matrix(
  c(
    1, 1, # Broadleaved woodland to Woodland
    2, 1, # Coniferous woodland to Woodland
    3, 4, # Arable and Horticulture to Cropland
    4, 3, # Improved Grassland to Grassland
    5, 3, # Neutral Grassland to Grassland
    6, 3, # Rough Grassland to Grassland
    7, 3, # Calcareous Grassland to Grassland
    8, 3, # Acid Grassland to Grassland
    9, 2, # Fen, Marsh and Swamp to Wetland
    10, 3, # Dwarf Shrub Heath to Grassland
    11, 3, # Heather grassland to Grassland
    12, 2, # Bog to Wetland
    13, 3, # Montane habitats to Grassland
    14, 7, # Inland Rock to Barren
    15, 6, # Saltwater to Water
    16, 6, # Freshwater to Water
    17, 7, # Supralittoral Rock to Barren
    18, 7, # Supralittoral Sediment to Barren
    19, 7, # Littoral Rock to Barren
    20, 7, # Littoral sediment to Barren
    21, 2, # Saltmarsh to Wetland
    22, 5, # Urban to Urban
    23, 5 # Suburban to Urban
  ),
  ncol = 2,
  byrow = TRUE
)

# The CEH data classification uses 21 different classes for 2015, and 2017 - 2024. Must group them accordingly, through the 
# creation of a translation matrix for the terra::classify function. Each row covers the old value, followed by the new.

conversion_matrix_2015 <- matrix(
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

message("Simplification matricies complete")


# Raster processing ----

## Land Cover 2000 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2000_land_cover_simplified.tif"))){

  message("'2000_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2000 <- rast(here::here("data", "Land_Cover", "lcm-2000-25m_6513786", "gb25_r1.tif"), lyrs = 1)

  # Check the projection
  crs(data_2000)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2000 <- classify(data_2000, conversion_matrix_2000)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2000, here::here("inter_data", "land_cover", "2000_land_cover_simplified.tif"), overwrite = TRUE)
  
  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2000_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself. Doesn't seem to work in the if loop for some reason?
  rm(list = c("data_2000", "reclassified_2000"))

} else {
  message("'2000_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2007 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2007_land_cover_simplified.tif"))){

  message("'2007_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2007 <- rast(here::here("data", "Land_Cover", "lcm-2007-25m_6513787", "lcm2007_25m_gb.tif"), lyrs = 1)

  # Check the projection
  crs(data_2007)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2007 <- classify(data_2007, conversion_matrix_2007)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2007, here::here("inter_data", "land_cover", "2007_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2007_land_cover_simplified.tif' generated")

  rm(list = c("data_2007", "reclassified_2007"))

} else {
  message("'2007_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2015 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2015_land_cover_simplified.tif"))){

  message("'2015_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2015 <- rast(here::here("data", "Land_Cover", "lcm-2015-25m_6513788", "lcm2015gb25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2015)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2015 <- classify(data_2015, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2015, here::here("inter_data", "land_cover", "2015_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2015_land_cover_simplified.tif' generated")
 
  # Then removes the files to clean up after itself
  rm(list = c("data_2015", "reclassified_2015"))

} else {
  message("'2015_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2017 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2017_land_cover_simplified.tif"))){

  message("'2017_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2017 <- rast(here::here("data", "Land_Cover", "lcm-2017-25m_6513789", "gb2017lcm25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2017)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2017 <- classify(data_2017, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2017, here::here("inter_data", "land_cover", "2017_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2017_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2017", "reclassified_2017"))

} else {
  message("'2017_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2018 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2018_land_cover_simplified.tif"))){

  message("'2018_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2018 <- rast(here::here("data", "Land_Cover", "lcm-2018-25m_6513790", "gb2018lcm25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2018)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2018 <- classify(data_2018, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2018, here::here("inter_data", "land_cover", "2018_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2018_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2018", "reclassified_2018"))

} else {
  message("'2018_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2019 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2019_land_cover_simplified.tif"))){

  message("'2019_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2019 <- rast(here::here("data", "Land_Cover", "lcm-2019-25m_6513791", "gb2019lcm25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2019)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2019 <- classify(data_2019, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2019, here::here("inter_data", "land_cover", "2019_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2019_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2019", "reclassified_2019"))

} else {
  message("'2019_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2020 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2020_land_cover_simplified.tif"))){

  message("'2020_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2020 <- rast(here::here("data", "Land_Cover", "lcm-2020-25m_6513792", "gb2020lcm25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2020)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2020 <- classify(data_2020, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2020, here::here("inter_data", "land_cover", "2020_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2020_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2020", "reclassified_2020"))

} else {
  message("'2020_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2021 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2021_land_cover_simplified.tif"))){

  message("'2021_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2021 <- rast(here::here("data", "Land_Cover", "lcm-2021-25m_6513793", "gblcm25m2021.tif"), lyrs = 1)

  # Check the projection
  crs(data_2021)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2021 <- classify(data_2021, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2021, here::here("inter_data", "land_cover", "2021_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2021_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2021", "reclassified_2021"))

} else {
  message("'2021_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2022 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2022_land_cover_simplified.tif"))){

  message("'2022_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2022 <- rast(here::here("data", "Land_Cover", "lcm-2022-25m_6513794", "gblcm2022_25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2022)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2022 <- classify(data_2022, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2022, here::here("inter_data", "land_cover", "2022_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2022_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2022", "reclassified_2022"))

} else {
  message("'2022_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2023 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2023_land_cover_simplified.tif"))){

  message("'2023_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # Then this is applied - first the original raster data is read in
  data_2023 <- rast(here::here("data", "Land_Cover", "lcm-2023-25m_6513795", "gblcm2023_25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2023)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2023 <- classify(data_2023, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2023, here::here("inter_data", "land_cover", "2023_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2023_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2023", "reclassified_2023"))

} else {
  message("'2023_land_cover_simplified.tif' already present - skipping")
}


## Land Cover 2024 ---- 

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists(here::here("inter_data", "land_cover", "2024_land_cover_simplified.tif"))){

  message("'2024_land_cover_simplified.tif' not found in 'inter_data/land_cover' - generating now")

  library(terra)

  # First the original raster data is read in
  data_2024 <- rast(here::here("data", "Land_Cover", "lcm-2024-25m_6513796", "gblcm2024_25m.tif"), lyrs = 1)

  # Check the projection
  crs(data_2024)  <- "epsg:27700"

  # Then it is reclassified
  reclassified_2024 <- classify(data_2024, conversion_matrix_2015)

  # And then it is written to a new intermediate file
  terra::writeRaster(reclassified_2024, here::here("inter_data", "land_cover", "2024_land_cover_simplified.tif"), overwrite = TRUE)

  # This process creates large temp files - now that the output is saved, this clears them.  
  terra::tmpFiles(remove = TRUE)

  message("'2024_land_cover_simplified.tif' generated")

  # Then removes the files to clean up after itself
  rm(list = c("data_2024", "reclassified_2024"))

} else {
  message("'2024_land_cover_simplified.tif' already present - skipping")
}

message("Tidying up intermediate files")

# At the end of the file, the conversion matricies are removed
rm("conversion_matrix_2000", "conversion_matrix_2007", "conversion_matrix_2015")

message("Raster pre-processing complete")
