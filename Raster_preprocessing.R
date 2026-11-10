
# First the raster dataset needs to be collapsed into 7 classes - Woodland, Wetland, Grassland, Cropland, Urban, Water, and Barren. 
# Initial research will use the 2017 and 2024 data, so I will process those.

# Originally (2000), the CEH data used 27 different classes. This will be the basis for the first conversion matrix. This is based 
# on the band values (27 in total, from 0 to 221 in different steps) and linking that to the subclass on page 3 of 
# "lcm2000_raster_dataset_details.pdf"

# Questions: I'm unsure about 43 -> 4. It is arable, and might fall under crop, but the key land cover is grass. However, I think 
# later iterations have it as crop, so I shall keep it as crop.

conversion_matrix_1 <- matrix(
  c(
    0, 6, # Ocean to Water
    11, 1, # Broadleaved woodland to Woodland
    21, 1, # Coniferous woodland to Woodland
    41, 4, # Arable cereals to Cropland
    42, 4, # Arable horticulture to Cropland (carrots, beans, potatoes, etc)
    43, 4, # Arable, non-rotational (orchard, setaside, arable grass) to Grassland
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
    151, 6, # Montane to Grassland (https://www.rspb.org.uk/birds-and-wildlife/uplands/a-guide-to-upland-habitats)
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

'''
conversion_matrix_1 <- matrix(
  c(
    1, 1, # Broadleaved woodland to Woodland
    2, 1, # Coniferous woodland to Woodland
    3, 5, # Boundaries and linear features (incl motorways) to urban
    4, 4, # Arable and Horticulture to Cropland
    5, 3, # Improved Grassland to Grassland
    6, 3, # Neutral Grassland to Grassland
    7, 3, # Calcareous Grassland to Grassland
    8, 3, # Acid Grassland to Grassland
    9, 3, # Bracken to Grassland
    10, 3, # dwarf shrub heath to Grassland
    11, 2, # Fen, Marsh and Swamp to Wetland
    12, 2, # Bog to Wetland    
    13, 6, # standing open water to Water
    14, 6, # river and streams to Water
    15, 6, # Montane to Grassland (https://www.rspb.org.uk/birds-and-wildlife/uplands/a-guide-to-upland-habitats)
    16, 7, # Inland rock to Barren
    17, 5, # Built up areas and gardens to Urban
    18, 7, # Supralittoral Rock to Barren
    19, 7, # Supralittoral Sediment to Barren
    20, 7, # Littoral Rock to Barren
    21, 7, # Littoral sediment to Barren
    22, 7, # Inshore sublittoral sediment to Barren
    23, 7, # Inshore sublittoral rock to Barren 
    24, 7, # Offshore shelf sediment to Barren
    25, 7, # Offshore shelf rock to Barren
    26, 7, # Continental shelf slope to Barren
    27, 6  # Oceanic seas to Water
  ),
  ncol = 2,
  byrow = TRUE
)
'''

# The CEH data classification uses 21 different classes from 2017 - 2024. must group them accordingly, through the creation of a 
# translation matrix for the raster::reclassify function. Each row covers the old value, followed by the new. This matrix is valid
# for 2017 and 2024 at least

conversion_matrix_2 <- matrix(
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
if(!file.exists("inter_data/land_cover/2000_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2000 <- raster("data/Land_Cover/lcm-2000-25m_6513786/gb25_r1.tif", package = "raster")

  # Then it is reclassified
  reclassified_2000 <- reclassify(data_2000, conversion_matrix_1)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2000, "inter_data/land_cover/2000_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

}

# Then removes the files to clean up after itself. Doesn't seem to work in the if loop for some reason?
rm(data_2000)

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2007_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2007 <- raster("data/Land_Cover/lcm-2007-25m_6513787/lcm2007_25m_gb.tif", package = "raster")

  # Then it is reclassified
  reclassified_2007 <- reclassify(data_2007, conversion_matrix_1)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2007, "inter_data/land_cover/2017_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(reclassified_2000, reclassified_2007)

  # Then removes the files to clean up after itself
  rm(data_2007)
  rm(reclassified_2000) # This was needed for the combined raster, so hadn't been deleted yet
  rm(reclassified_2007)
}


# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2015_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2015 <- raster("data/Land_Cover/lcm-2015-25m_6513788/lcm2015gb25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2015 <- reclassify(data_2015, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2015, "inter_data/land_cover/2015_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2015)

  # Then removes the files to clean up after itself

}

rm(data_2015)
rm(reclassified_2015)

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2017_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2017 <- raster("data/Land_Cover/lcm-2017-25m_6513789/gb2017lcm25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2017 <- reclassify(data_2017, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2017, "inter_data/land_cover/2017_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2017)

  # Then removes the files to clean up after itself
  rm(data_2017)
  rm(reclassified_2017)
}


# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2018_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2018 <- raster("data/Land_Cover/lcm-2018-25m_6513790/gb2018lcm25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2018 <- reclassify(data_2018, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2018, "inter_data/land_cover/2018_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2018)

  # Then removes the files to clean up after itself
  rm(data_2018)
  rm(reclassified_2018)
}


# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2019_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2019 <- raster("data/Land_Cover/lcm-2019-25m_6513791/gb2019lcm25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2019 <- reclassify(data_2019, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2019, "inter_data/land_cover/2019_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2019)

  # Then removes the files to clean up after itself
  rm(data_2019)
  rm(reclassified_2019)
}



# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2020_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2020 <- raster("data/Land_Cover/lcm-2020-25m_6513792/gb2020lcm25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2020 <- reclassify(data_2020, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2020, "inter_data/land_cover/2020_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2020)

  # Then removes the files to clean up after itself
  rm(data_2020)
  rm(reclassified_2020)
}



# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2021_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2021 <- raster("data/Land_Cover/lcm-2021-25m_6513793/gblcm25m2021.tif", package = "raster")

  # Then it is reclassified
  reclassified_2021 <- reclassify(data_2021, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2021, "inter_data/land_cover/2021_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2021)

  # Then removes the files to clean up after itself
  rm(data_2021)
  rm(reclassified_2021)
}



# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2022_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2022 <- raster("data/Land_Cover/lcm-2022-25m_6513794/gblcm2022_25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2022 <- reclassify(data_2022, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2022, "inter_data/land_cover/2022_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2022)

  # Then removes the files to clean up after itself
  rm(data_2022)
  rm(reclassified_2022)
}



# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2023_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # Then this is applied - first the original raster data is read in
  data_2023 <- raster("data/Land_Cover/lcm-2023-25m_6513795/gblcm2023_25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2023 <- reclassify(data_2023, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2023, "inter_data/land_cover/2023_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2023)

  # Then removes the files to clean up after itself
  rm(data_2023)
  rm(reclassified_2023)
}

# And the same occurs for 2024

# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/land_cover/2024_land_cover_simplified.tif") || 
  !file.exists("inter_data/land_cover/combined_land_cover_simplified.tif")){

  library(raster)

  # First the original raster data is read in
  data_2024 <- raster("data/Land_Cover/lcm-2024-25m_6513796/gblcm2024_25m.tif", package = "raster")

  # Then it is reclassified
  reclassified_2024 <- reclassify(data_2024, conversion_matrix)

  # And then it is written to a new intermediate file
  writeRaster(reclassified_2024, "inter_data/land_cover/2024_land_cover_simplified.tif", format = "GTiff", overwrite = TRUE)

  # And merges it into the combined raster
  combined_LC <- stack(combined_LC, reclassified_2024)

  # Then removes the files to clean up after itself
  rm(data_2024)
  rm(reclassified_2024)
}


# Theres uncertainty over issues with the classification between 2017 and 2024. Going to simplfy and analyse the rest too.



# And then removes the conversion matrix to clean up
rm(conversion_matrix)
rm(reclassified_2000) # This was needed for the combined raster initiation , so might not have been deleted yet

