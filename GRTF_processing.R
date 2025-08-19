rm(list = ls())

##################### Create code to read in Waterdata page from sites visit work book ###############################################
library(readxl)
library(dplyr)
library(ggplot2)
library(scales)


########################   Read in excel data   ##############################

# Read the Chloride data from the WaterData sheet in the siteVisits.xlsx workbook
GRTF <- read_excel(path = "./03_incremental/Raw_GRTF_2024.xlsm", sheet = "Master_data")

GRTF_sites <- read_excel( path = "./03_incremental/Raw_GRTF_2024.xlsm", sheet = "Sites")

#filter the GRTF data set to only include sites associated with this project
GRTF <- GRTF %>%
  filter(Site_ID %in% c(4,5,6,9,10,11,21,22))

#Create a stream col that has the site names that are associated with my sites
GRTF <- GRTF %>%
  select(-c("No.",
            "Month",
            "Set #","Longitude",
            "Latitidue",
            "Current_Site_Status",
            "Event",
            "Total\r\nColiforms",
            "DO\r\nConcentration (mg/L)",
            "DO\r\nSaturation (%)",
            "E. coli",                  
            "pH",
            "Turbidity (NTU)",
            "Conductivity",
            "Total\r\nDissolved Solids", 
            "Total Suspended Solids",
            "% Fine\r\nSediment",
            "Air Temp °F",
            "Barometric Pressure (mmHG)",
            "Calcium (mg/L)",
            "Magnesium (mg/L)",
            "Time",                      
            "Hardness"))
# Convert Site_ID in GRTF to numeric
GRTF <- GRTF %>%
  mutate(Site_ID = as.numeric(Site_ID))

#Create a stream col with the site names used in this project
GRTF <- GRTF %>%
  left_join(GRTF_sites %>% select(Site_ID, stream), by = "Site_ID")

# Define the mapping of streams to development levels
development_mapping <- c(
  "West Fork Below Golf" = "High", "West Fork Mouth" = "High", "Middle Fork Below Lake" = "High",
  "South Fork Mouth" = "Medium", "South Fork Ousel" = "Medium", "Middle Fork Mouth" = "Medium",
  "North Fork Above LMR" = "Low", "North Fork Mouth" = "Low"
)

# Add the development column to the data frame
GRTF <- GRTF %>%
  mutate(development = development_mapping[stream])

# Convert the date column to Date format
GRTF$Date <- as.Date(GRTF$Date)

# Define a function to categorize months
get_months <- function(date) {
  month <- as.numeric(format(date, "%m"))
  return(month.abb[month])
}

# Add a month column to the GRTF data frame
GRTF$month <- sapply(GRTF$Date, get_months)

#Assign colors to diffrent development catagorerys  
color_development <- c("High"="purple", "Medium" = "orange", "Low" = "green")

windows(width = 8, height = 6)
# Convert the column to numeric, handling non-numeric values
GRTF$`Nitrate + Nitrite (mg/L)` <- as.numeric(as.character(GRTF$`Nitrate + Nitrite (mg/L)`))

# Check for and handle NAs if necessary
GRTF <- GRTF[!is.na(GRTF$`Nitrate + Nitrite (mg/L)`), ]

NO3_Hist_GRTF <- ggplot(data = GRTF,
                        aes(
                          x = Date,
                          y = `Nitrate + Nitrite (mg/L)`,
                          group = Year,
                          color = development
                        )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  #geom_hline(yintercept = 300, linetype = "dashed", color = "red") +
  #scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")"),
  #                   limits = c(0,700)) +
  scale_x_date(breaks = date_breaks("5 year"), labels = date_format("%b %Y")) +
  scale_color_manual(values = color_development) +
  theme_minimal() +
  labs(title = 
         "West Fork Gallatin Watershed 2009-2010",
       x = "Time", y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

NO3_Hist_GRTF


