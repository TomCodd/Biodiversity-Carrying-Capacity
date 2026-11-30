

# Not in function ----
# https://stackoverflow.com/questions/38351820/negation-of-in-in-r
`%!in%` = Negate(`%in%`) 

# Mode in function ----
# https://stackoverflow.com/questions/2547402/how-to-find-the-statistical-mode
statsmode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Method speed test ----

#times <- c()
#for( i in 1:100){
#  time_1 <- Sys.time()

  # method goes here

#  time_2 <- Sys.time()
#  times <- c(times, difftime(time_1, time_2, units = "secs"))
#}

#message(paste0("Time taken: ", mean(times)))

# Commenting in and out functions ----

# This function allows batch commenting via direct R file editing. 
commentOut <- function(file, lines, comment = "# ", file_saved = FALSE){

  # A check to make sure everything is saved - to make sure line positions are correct
  if(file_saved == FALSE){
    message("'file_saved' is set to FALSE. Please make sure all files are saved before running this function.
    If you do not, loss of work may occur. Once done, set file_saved to TRUE via 'file_saved = TRUE'")
  } else {

    # Read file in
    file_to_comment <- read.delim(file, quote = "", header = FALSE, blank.lines.skip = FALSE, strip.white = FALSE)
    
    # Goes through each line where a comment is wanted
    for(i in 1:length(lines)){

      # Finds the right line number
      line_number <- lines[i]

      # Checks if its the end of the file. Stops if it is and skips. 
      if(line_number > nrow(file_to_comment)){
        next
      }

      # Edits that line by appending the pre-set comment string to the start of the line
      file_to_comment[line_number, "V1"] <- paste0(comment, file_to_comment[line_number, "V1"])
    }

    # Saves the file
    write.table(file_to_comment, file, quote = FALSE, col.names = FALSE, row.names = FALSE)
  }
}


# This function allows batch comment removal via direct R file editing. 
commentIn <- function(file, lines, comment = "# ", file_saved = FALSE){

  # A check to make sure everything is saved - to make sure line positions are correct
  if(file_saved == FALSE){
    message("'file_saved' is set to FALSE. Please make sure all files are saved before running this function.
    If you do not, loss of work may occur. Once done, set file_saved to TRUE via 'file_saved = TRUE'")
  } else {

    # Read file in
    file_to_uncomment <- read.delim(file, quote = "", header = FALSE, blank.lines.skip = FALSE, strip.white = FALSE)

    # Goes through each line where a comment is wanted
    for(i in 1:length(lines)){

      # Finds the right line number
      line_number <- lines[i]

      #finds length of comment
      comment_length <- nchar(comment)

      # Checks line is commented out correctly
      if(substr(file_to_uncomment[line_number, "V1"], 1, comment_length) == comment){

        # If it is, removes comment
        file_to_uncomment[line_number, "V1"] <- substr(file_to_uncomment[line_number, "V1"], comment_length+1, NULL)
      }
    }

    # Saves file
    write.table(file_to_uncomment, file, quote = FALSE, col.names = FALSE, row.names = FALSE)
  }
}

# Speed testing raster methods ----

# # Testing extract functions, from the examples
# r <- raster(ncol=36, nrow=18, vals=rep(1:6, 108))
# polys <- spPolygons(cds1, cds2)
# 
# r_masked <- mask(r, polys)
# plot(r_masked)
# plot(polys)
# 
# v <- extract(r, polys)
# 
# 
# v_2 <- extract(r, polys, weights=TRUE, fun=mean)
# # equivalent to:
# v_3 <- extract(r, polys, weights=TRUE)
# v_4 <- sapply(v_3, function(x) if (!is.null(x)) {sum(apply(x, 1, prod)) / sum(x[,2])} else NA)
# 
# table_v_1 <- table(unlist(v))
# v_5 <- extract(r, polys, weights=TRUE, normalizeWeights = TRUE)
# v_5_1 <- as.data.frame(v_5[[1]])
# v_5_1_agg <- stats::aggregate(v_5_1$weight, by = list(v_5_1$value), FUN = sum)
# 
# v_5_unlist <- unlist(v_5)
# v_5_agg <- stats::aggregate(v_5$weight, by = list(v_5$value), FUN = sum)
# 
# 
# 
# times <- c()
# for( i in 1:100){
#   time_1 <- Sys.time()
# 
#     # method goes here
#   
# LC_results_quick <- data.frame(matrix(ncol = 3, nrow = 0))
# colnames(LC_results) <- c('Var1', 'value', 'polygon')
# 
# for(i in 1:length(polys)){
#   r_crop <- crop(r, polys[i])
#   r_crop <- mask(r, polys[i])
#   r_crop_vals <- as.data.frame(table(r_crop@data@values))
#   r_crop_vals$value <- r_crop_vals$Freq/sum(r_crop_vals$Freq)
#   r_crop_vals$Freq <- NULL
#   r_crop_vals$polygon <- i
#   LC_results_quick <- rbind(LC_results_quick, r_crop_vals)
# }
# 
# 
#   time_2 <- Sys.time()
#   times <- c(times, time_2-time_1)
# }
# 
# message(paste0("Method 1 time: ", mean(times)))
#   
# 
# 
# 
# 
# 
# times <- c()
# for( i in 1:100){
#   time_1 <- Sys.time()
# 
#     # method goes here
#   
#   
# v_5 <- extract(r, polys, weights=TRUE, normalizeWeights = TRUE)
# 
# LC_results <- data.frame(matrix(ncol = 3, nrow = 0))
# colnames(LC_results) <- c('Group.1', 'x', 'polygon')
# 
# for(i in 1:length(v_5)){
#   v_5_i <- as.data.frame(v_5[[i]])
#   v_5_i_agg <- stats::aggregate(v_5_i$weight, by = list(v_5_i$value), FUN = sum)
#   v_5_i_agg$polygon <- i
#   LC_results <- rbind(LC_results, v_5_i_agg)
# }
# 
# 
#   time_2 <- Sys.time()
#   times <- c(times, time_2-time_1)
# }
# 
# message(paste0("Method 2 time: ", mean(times)))
#   
# 
# 
# 
# 
# 
# times <- c()
# for( i in 1:100){
#   time_1 <- Sys.time()
# 
#     # method goes here
#   
# v_6 <- extract(r, polys, weights=TRUE)
# 
# LC_results_v6 <- data.frame(matrix(ncol = 3, nrow = 0))
# colnames(LC_results_v6) <- c('Group.1', 'x', 'polygon')
# 
# for(i in 1:length(v_6)){
#   v_6_i <- as.data.frame(v_6[[i]])
#   v_6_i_agg <- stats::aggregate(v_6_i$weight, by = list(v_6_i$value), FUN = sum)
#   v_6_i_agg$polygon <- i
#   LC_results_v6 <- rbind(LC_results_v6, v_6_i_agg)
# }
# 
# 
#   time_2 <- Sys.time()
#   times <- c(times, time_2-time_1)
# }
# 
# message(paste0("Method 3 time: ", mean(times)))
#   
# 
# # Speed test results, avg over 100 runs - fast: 0.03016. Method 2: 0.08624. Method 3: 0.08564
# # Fast is  ~65% faster, Method 3 beats method 2 for the same results. Over a df the size we have, I don't think fast
# # Will degrade impact much.
# 
# 
# 
# 
# 
# 
# 
# # Batch 2 of tests
# 
# times_1 <- c()
# for(j in 1:5){
#   time_1 <- Sys.time()
# 
#     LC_results_quick <- data.frame(matrix(ncol = 3, nrow = 0))
#     colnames(LC_results_quick) <- c('Var1', 'value', 'polygon')
#   
#     for(i in 1:nrow(year_squares_shp)){
# 
#       if(year_squares_shp[i,]$PLAN_NO %in% c("SV8708", "SV9211")){  # This is in the scilly isles, just outside the reach. 
#         r_crop_2 <- data.frame(Var1 = NA, value = NA)
#       } else {
#         r_crop <- terra::crop(Land_Cover, year_squares_shp[i, ])
#         r_crop_1 <- terra::mask(r_crop, year_squares_shp[i, ])
#         r_crop_2 <- as.data.frame(table(values(r_crop_1)))
#         r_crop_2$value <- r_crop_2$Freq/sum(r_crop_2$Freq)
#         r_crop_2$Freq <- NULL
#       }
#       r_crop_2$polygon <- year_squares_shp[i,]$PLAN_NO
#       LC_results_quick <- rbind(LC_results_quick, r_crop_2)
#     }
# 
#   time_2 <- Sys.time()
#   times_1 <- c(times_1, difftime(time_2, time_1, units = "secs"))
# }
# 
# message(paste0("Time taken method 1: ", mean(times_1)))
# 
# 
# library(dplyr)
# 
# times_2 <- c()
# for(i in 1:5){
# 
#   time_1 <- Sys.time()
#   # extract terra is much better than raster, no real improvement from masking
#   year_squares_key <- as.data.frame(year_squares_shp[,"PLAN_NO"])
#   year_squares_key$ID <- rownames(year_squares_key)
#   extracted_LC <- terra::extract(Land_Cover, year_squares_shp, ID = TRUE, weights = TRUE)
# 
#   # tested against aggregate, much faster
#   extracted_LC_agg <- extracted_LC %>%
#     group_by(ID, BinValues) %>% 
#     summarise(weight = sum(weight)) %>%
#     mutate(percentage = weight / sum(weight))
#   
#   extracted_LC_agg$weight <- NULL
#   extracted_LC_agg$ID <- as.character(extracted_LC_agg$ID)
#   extracted_LC_agg_joined <- left_join(extracted_LC_agg, year_squares_key, by = "ID")
#   extracted_LC_agg_joined$ID <- NULL
# 
#   time_2 <- Sys.time()
#   times_2 <- c(times_2, difftime(time_2, time_1, units = "secs"))
# }
#   
# message(paste0("Time taken method 2: ", mean(times_2)))
# 
# 
# 
# times_3 <- c()
# for( i in 1:5){
# 
#   time_1 <- Sys.time()
#   # extract terra is much better than raster, no real improvement from masking
#   year_squares_key <- as.data.frame(year_squares_shp[,"PLAN_NO"])
#   year_squares_key$ID <- rownames(year_squares_key)
#   extracted_LC <- terra::extract(Land_Cover, year_squares_shp, exact = TRUE, ID = TRUE, weights = TRUE)
# 
#   # tested against aggregate, much faster
#   extracted_LC_agg <- extracted_LC %>%
#     group_by(ID, BinValues) %>% 
#     summarise(weight = sum(weight)) %>%
#     mutate(percentage = weight / sum(weight))
#   
#   extracted_LC_agg$weight <- NULL
#   extracted_LC_agg$ID <- as.character(extracted_LC_agg$ID)
#   extracted_LC_agg_joined_exact <- left_join(extracted_LC_agg, year_squares_key, by = "ID")
#   extracted_LC_agg_joined_exact$ID <- NULL
# 
#   time_2 <- Sys.time()
#   times_3 <- c(times_3, difftime(time_2, time_1, units = "secs"))
# }
#   
# message(paste0("Time taken method 3: ", mean(times_3)))
# 
#     
# library(exactextractr)
#     
# times_4 <- c()
# for(i in 1:5){
# 
#   time_1 <- Sys.time()
# 
# 
#   # extract terra is much better than raster, no real improvement from masking
#   year_squares_key <- as.data.frame(year_squares_shp[,"PLAN_NO"])
#   year_squares_key$ID <- rownames(year_squares_key)
# 
#   year_squares_shp
#   extracted_LC <- exact_extract(Land_Cover, year_squares_shp)
#   bound_together <- dplyr::bind_rows(extracted_LC, .id = "ID")
# 
#   bound_together_agg <- bound_together %>%
#     group_by(ID, value) %>% 
#     summarise(coverage_fraction = sum(coverage_fraction)) %>%
#     mutate(percentage = coverage_fraction / sum(coverage_fraction))
#     
#   bound_together_agg$coverage_fraction <- NULL
#   bound_together_agg$ID <- as.character(bound_together_agg$ID)
#   bound_together_agg <- left_join(bound_together_agg, year_squares_key, by = "ID")
#   bound_together_agg$ID <- NULL
# 
#   time_2 <- Sys.time()
#   times_4 <- c(times_4, difftime(time_2, time_1, units = "secs"))
# }
# 
# message(paste0("Time taken method 4: ", mean(times_4)))
#     
#     
# # And now we have multiple results!
# # LC_results_quick ~ 30.46 sec, not exact results 
# plot(r_crop_1)
# # extracted_LC_agg_joined ~ 28.41 sec, not exact results
# # extracted_LC_agg_joined_exact ~ 449.21 s, exact results
# # bound_together_agg ~ 4.48 s, exact results. Wow
# 
# 
# 
# 
# # Quick speed test - taken from the BBS survey area. dplyr method is ~35% faster
# 
# times <- c()
# for( i in 1:10){
#   time_1 <- Sys.time()
# 
#   # method goes here
#   BTO_base_data <- aggregate(BTO_totals$total_count, list(BTO_totals$YearSquare_ID, BTO_totals$year, BTO_totals$square, BTO_totals$species_code), FUN=max)
#   names(BTO_base_data) <- c("YearSquare_ID", "year", "square", "species_code", "total_count")
# 
#   time_2 <- Sys.time()
#   times <- c(times, difftime(time_1, time_2, units = "secs"))
# }
# 
# 
# times2 <- c()
# for( i in 1:10){
#   time_1 <- Sys.time()
# 
#   # method goes here
#   BTO_base_data_2 <- BTO_totals %>%
#     group_by(YearSquare_ID, year, square, species_code) %>%
#     summarise(total_count = max(total_count))
# 
#   time_2 <- Sys.time()
#   times2 <- c(times2, difftime(time_1, time_2, units = "secs"))
# }
  