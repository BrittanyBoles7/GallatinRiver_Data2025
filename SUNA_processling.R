#IN YOUR 03_incremental folder MAKE SURE TO ADD A SEPRATE FOLDER WITH THE DATA FILES THAT YOU WANT READ IN. CALL THIS NEW DATA FILE read_files. 

#MAKE SURE TO SET WORKING DIRECTORY TO WHERE YOUR DATA IS STORED. TO SET DIRECTORY GO TO Session -> Set Working Directory -> Choose Directory -> SELECT THE 03_incremental folder IN THE PIPELINE WHERE YOU HAVE SOTRED YOUR DATA.**************************************************************************************

rm(list = ls())


# List all .csv files in the directory for each SUNA. Can add or remove SUNA by adding a new suna # file with a new read_file. MAKE SURE THAT YOU ADD THE DATA THAT YOU WANT READ INTO THE read_files location. 
files1284 <- list.files(path = "./03_incremental/1284/read_files/", pattern = "*.csv", full.names = TRUE)

files1286 <- list.files(path = "./03_incremental/1286/read_files/", pattern = "*.csv", full.names = TRUE)

files1290 <- list.files(path = "./03_incremental/1290/read_files/", pattern = "*.csv", full.names = TRUE)

files1291 <- list.files(path = "./03_incremental/1291/read_files/", pattern = "*.csv", full.names = TRUE)

# Define a function that allows you to read in a single file
read_file <- function(file) {
  data <- read.table(
    file = file,
    skip = 8,
    sep = ",",
    header = FALSE,
    #the col Classes() function used here chooses which col to keep from the original data set. Set col as "NULL" if unwanted. It helps to ref the original data file. 
    colClasses = c(
      "character",
      rep("character", times = 2),
      "numeric",
      "numeric",
      rep("numeric", times = 7)
    ),
    col.names = c(
      "suna_idx",
      "date",
      "timeOfDay",
      "nitrate_orig_uMol",
      "nitrate_orig_mgL",
      "nitrate_proc_uMol",
      "nitrate_proc_mgL",
      "linear",
      "constant",
      "abs_RMSE",
      "abs_253.92",
      "abs_349.71"
    )
  )
  return(data)
}

# Combine all files for each SUNA into a single vector
all_files <- c(files1284, files1286, files1290, files1291)

# Apply read_file to each file
data_list <- lapply(all_files, read_file)

# Combine all data frames into one
suna_data <- do.call(rbind, data_list)

#Combines the date and time of day column. 
time_MST <- as.POSIXct(
  x = paste(suna_data$date, suna_data$timeOfDay),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)

# Load the lubridate package
library(lubridate)
# Convert time from UTC to MST (Mountain Standard Time)
time_MST <- with_tz(time_MST, "MST")


#creates the `table` data.frame by copying data from the `data`
suna_data <- cbind(
  time_MST = time_MST,
  suna_data[, 1:length(suna_data)]
)

####################################Simplify the `data` data.frame by creating a new data.frame called `suna`.########################
#This new data.frame called suna is a simplified version removing and combining rows from `data`

#create a copy of data that you can then simplify without risking removing important data. 
suna <- suna_data

# Control what columns you have in `table`. Remove columns from `data` by using - and what ever row number you don't want. View column names by using colnames(table)
suna <- suna[,-5] #nMol data 
suna <- suna[,-6] #nMol data
suna <- suna[,-7:-12] #liner, constant and abss cols



##################### Create code to read in SUNAs location page from sitesVisit work book and SUNA_location sheet ###############################################
library(readxl)
library(dplyr)

# Read the data from the SUNAs_location sheet in the siteVisits.xlsx workbook
deployments <- read_excel(path = "./03_incremental/siteVisits.xlsx", sheet = "SUNAs_location")


# Function to assign stream based on suna_idx and date range
assign_stream <- function(suna_idx, time_MST, deployments) {
  deployment_info <- deployments %>%
    filter(suna_idx == !!suna_idx & time_MST >= deployment & time_MST <= retrieval)
  if (nrow(deployment_info) > 0) {
    return(deployment_info$stream[1])
  } else {
    return(NA)
  }
}

# Apply the assing_stream() function to each row in the main data frame using dplyr
suna <- suna %>%
  rowwise() %>%
  mutate(Stream = assign_stream(suna_idx, time_MST, deployments))
# Convert the date column to Date format
suna$date <- as.Date(suna$date)

################################   Crude data clean up  ########################
#Remove records that are below zero because values below zero likely indicate 
#that the SUNA was not in the water when taking these measurements. ie when 
#readings were below 0. 
suna <- suna[suna$nitrate_proc_mgL> 0.05 & suna$nitrate_proc_mgL < 0.75,]

################################## Further filter suna data ####################



# Define a function called get_season() to categorize months into seasons
get_season <- function(date) {
  month <- as.numeric(format(date, "%m"))
  if (month %in% 1:3) {
    return("Winter")
  } else if (month %in% 4:6) {
    return("Spring")
  } else if (month %in% 7:9) {
    return("Summer")
  } else {
    return("Fall")
  }
}

# Add a season column to the algae data frame
suna$season <- sapply(suna$date, get_season)

# Define a function to categorize months
get_months <- function(date) {
  month <- as.numeric(format(date, "%m"))
  if (month %in% 1) {
    return("Jan")
  } else if (month %in% 2) {
    return("Feb")
  } else if (month %in% 3) {
    return("Mar")
  }else if (month %in% 4) {
    return("Apr")
  }else if (month %in% 5) {
    return("May")
  }else if (month %in% 6) {
    return("June")
  }else if (month %in% 7) {
    return("July")
  }else if (month %in% 8) {
    return("Aug")
  }else if (month %in% 9) {
    return("Sep")
  }else if (month %in% 10) {
    return("Oct")
  }else if (month %in% 11) {
    return("Nov")
  }else {
    return("Dec")
  }
}

# Add a season column to the algae data frame
suna$month <- sapply(suna$date, get_months)


###############Add in Gallatin discharge data from Gallatin Gateway ############
library(dataRetrieval)

# Gallatin River near Gallatin Gateway, MT
#Gallatin River above Deer Creek, near Big Sky, MT - USGS-06043120
siteNumber <- "06043120"
GallatinInfo <- readNWISsite(siteNumber)
parameterCd <- "00060"
#crate date range for discharge data
start_dis_2024 <- as.Date("2024-06-16")
end_dis_2024 <- as.Date("2026-01-01")

# Raw daily data:
#2024
Discharge <- readNWISdv(siteNumber, parameterCd,
                             start_dis_2024 , end_dis_2024 )
# Normalize the discharge data to fit within the range of 0 to 1
Discharge$scaled_discharge <- (Discharge$X_00060_00003 - min(Discharge$X_00060_00003)) / 
  (max(Discharge$X_00060_00003) - min(Discharge$X_00060_00003))

# Merge the datasets on the Date column
suna <- merge(suna, Discharge, by.x = "date", by.y = "Date")



######### filter suna data by season ############
#filter suna data to only summer data points
suna_summer <- suna %>%
  filter(season == "Summer")
#filter suna data to only fall data points
suna_fall <- suna %>%
  filter(season == "Fall")
#filter suna data to only winter data points
suna_winter <- suna %>%
  filter(season == "Winter")
#filter suna data to only spring data points
suna_spring <- suna %>%
  filter(season == "Spring")


######### remove data from suna 1291 #############
#filter suna data to remove data from suna 1291
suna_rm_1291 <- suna %>%
  filter(suna_idx != "SATNPRO1291")
#filter suna data to only summer data points w/o 1291
suna_summer_rm <- suna_rm_1291 %>%
  filter(season == "Summer")
#filter suna data to only fall data points w/o 1291
suna_fall_rm <- suna_rm_1291 %>%
  filter(season == "Fall")
#filter suna data to only winter data points w/o 1291
suna_winter_rm <- suna_rm_1291 %>%
  filter(season == "Winter")


#  #this filter does not really clean up the suna data...
# #filter suna data to remove data from suna 1291
# suna_rm_1291_1290 <- suna_rm_1291 %>%
#   filter(suna_idx != "SATNPRO1290")
# #filter suna data to only summer data points w/o 1291
# suna_summer_rm_1291_1290 <- suna_rm_1291_1290 %>%
#   filter(season == "Summer")
# #filter suna data to only fall data points w/o 1291
# suna_fall_rm_1291_1290 <- suna_rm_1291_1290 %>%
#   filter(season == "Fall")
# #filter suna data to only winter data points w/o 1291
# suna_winter_rm_1291_1290 <- suna_rm_1291_1290 %>%
#   filter(season == "Winter")
# # WHEN YOU REMOVE SUNA 1290 YOU TAKE AWAY CLEAN/SMOOTH DATA FROM BELOW GOLF BETWEEN SEPT AND OCT. 















### END OF CURRENT WORKING CODE :) ####


















############################################### Attempt at a good data clean up #######################################
clean_data <- function(data, x) {
  # Initialize an empty vector to store indices of bad values
  bad_indices <- c()
  
  # Loop through the data to calculate slopes and identify bad values
  for (n in 1:(nrow(data) - 1)) {
    slope <- (data$nitrate_proc_mgL[n + 1] - data$nitrate_proc_mgL[n]) / 2
    if (!is.na(slope) && (slope < -x || slope > x)) {
      bad_indices <- c(bad_indices, n)
    }
  }
  
  # Remove bad values
  if (length(bad_indices) > 0) {
    data <- data[-bad_indices, ]
  }
  
  return(data)
}



calculate_threshold <- function(data) {
  # Calculate slopes for the data
  slopes <- numeric(nrow(data) - 1)
  for (n in 1:(nrow(data) - 1)) {
    slopes[n] <- (data$nitrate_proc_mgL[n + 1] - data$nitrate_proc_mgL[n]) / 2
  }
  
  # Remove NA values from slopes
  slopes <- slopes[!is.na(slopes)]
  
  # Calculate mean and standard deviation of slopes
  mean_slope <- mean(slopes)
  sd_slope <- sd(slopes)
  
  # Calculate the threshold value (e.g., 3 standard deviations from the mean)
  threshold <- mean_slope + 3 * sd_slope
  
  return(threshold)
}

# Example usage
# data <- read.csv("your_data_file.csv")

# Calculate the threshold value
x_value <- calculate_threshold(data)

# Clean the data using the calculated threshold
cleaned_data <- clean_data(data, x_value)











############################# Save data to .csv #########################################3

## If you want to save your `data` you can do it by un-commenting the code below.
# file <- "./04_product/suna_data.csv"
# write.suna(
#   x = data,
#   file = file,
#   sep = ",",
#   row.names = FALSE,
#   append = TRUE
# )

# Add the `suna` to the product folder as a simplified version
file <- "./04_product/suna_mgL_table.csv"
write.table(
  x = suna,
  file = file,
  sep = ",",
  row.names = FALSE,
  append = TRUE
)

#### Now we can format data to be entered into our related DataModel####

#Combines the date and time of day column. 
time <- as.POSIXct(
  x = paste(data$date, data$timeOfDay),
  format = "%Y-%m-%d %H:%M:%S",
  tz = "UTC"
)
#creates the `dmtable` (data model table) data.frame by copying data from the `data`
dmtable <- cbind(
  time = time,
  data[, 1:length(data)]
)

#check column names from my table data frame
colnames(dmtable)

#simplify the table to a format that i want in my data model.
dmtable <- dmtable[,c(-3:-7, -9:-13) ]

#ADD WHAT REF UPDATE IS ASSOCIATED WITH THE ASSOCIATED RETRIEVAL!!!!
retrieval_idx <- 1

# add a new column named 'ref_update_idx' to dmtable
dmtable$retrieval_idx <- retrieval_idx


####*** still needs to be worked on from here
