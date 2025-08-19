rm(list = ls())

##################### Create code to read in Waterdata page from sites visit work book ###############################################
library(readxl)
library(dplyr)
library(ggplot2)
library(plotly)
library(scales)
library(patchwork)
library(ggpmisc)
library(ggpubr)
library(ggnewscale)


########################   Read in excel data   ##############################
  #read in seal and dionex data from lab
  water <- read_excel(path = "./03_incremental/Raw_Conti_data.xlsx", sheet = "waterdata")
  
  
  site_visits <- read_excel(path = "./03_incremental/Raw_Conti_data.xlsx", sheet = "site_visits")
    # Combine Date and Time columns into a single DateTime column
    site_visits <- site_visits %>%
    mutate(Date = as.character(Date),
           Time = format(as.POSIXct(Time, format="%H:%M:%S"), "%H:%M:%S"))
    site_visits <- site_visits %>%
    mutate(DateTime = as.POSIXct(paste(Date, Time), format="%Y-%m-%d %H:%M:%S"))
  
  #read in Gallatin River Task Force data master data set
  GRTF <- read_excel(
    "03_incremental/Raw_GRTF_2024.xlsm",
    col_types = c(
      "numeric",
      "numeric",
      "date",
      "text",
      "text",
      "text",
      "numeric",
      "numeric",
      "numeric",
      "text",
      "text",
      "numeric",
      "numeric",
      "numeric",
      "numeric",
      "text",
      "numeric",
      "numeric",
      "text",
      "text",
      "numeric",
      "text",
      "text",
      "numeric",
      "numeric",
      "text",
      "numeric",
      "numeric",
      "numeric",
      "text",
      "numeric",
      "text",
      "text",
      "numeric",
      "text"
    )
  )
  #read in gallatin river task force site locations
  GRTF_sites <- read_excel( path = "./03_incremental/Raw_GRTF_2024.xlsm", sheet = "Sites")
  
  #read in west fork Gallatin watershed development data
  parcels <- read_excel("03_incremental/BigSkyParcelDevelopment.xlsx")
  
#####################     Data conversion for water-GRTF data join#############  
#####################    Clean up GRTF data for Join     #####################
    # Convert specified columns from µg/L to mg/L
  water <- water %>%
    mutate(
      NO3_mgNL = NO3_ugNL / 1000,
      NO2_mgNL = NO2_ugNL / 1000,
      `NO3+NO2_ugNL` = `NO3+NO2_ugNL` / 1000,
      NH4_mgNL = NH4_ugNL / 1000,
      PO4_mgPL = PO4_ugPL / 1000
    )
  
  #remove blanks from data set
  water <- water %>%
    filter(Sample_type %in% c("Normal"))
  
  #add NO3+NO2 col
  water$`Nitrate + Nitrite (mg/L)` <- water$NO3_mgNL + water$NO2_mgNL
  water$`Inorganic N (mg/L)`<- water$`Nitrate + Nitrite (mg/L)` + water$NH4_mgNL
  
  #add time of sample collection info to the water dataframe
  # Convert Date columns to Date type
  site_visits <- site_visits %>%
    mutate(Date = as.Date(Date))
  water <- water %>%
    mutate(Date = as.Date(Date))
  
  # Merge the dataframes on Date and Location/Site columns to assign date time to each sample
  merged_df <- left_join(water, site_visits, by = c("Date" = "Date", "Location" = "Location"))
  
  # Add Time column to water dataframe
  water <- merged_df %>%
    mutate(Time = ifelse(is.na(Time), NA, Time))
  
  #Remove col from GRTF data set that I dont want
  # Select relevant columns
  water <- water %>%
    select(c("Location",
             "Date", "DateTime",
             "NO3_mgNL", "NO2_mgNL", "NH4_mgNL", "Nitrate + Nitrite (mg/L)",
             "Inorganic N (mg/L)", "PO4_mgPL",
             "Chloride_mgL", "Sulfate_mgL",
             "15N_NO3", "18O_NO3"
             ))
  # water <- water %>%
  #   select(-c("sample_id",
  #             "bottel_id",
  #             "sample_type",
  #             "NO3_ugNL",
  #             "NO2_ugNL",
  #             "NO3+NO2_ugNL",
  #             "NH4_ugNL",
  #             "PO4_ugPL"
  #             ,"Event"
  #             , "Time"
  #             ))
  
  # Rename specific columns
  water <- water %>%
    rename(
      `Chloride (mg/L)` = Chloride_mgL,
      `Sulfate (mg/L)` = Sulfate_mgL,
      `Nitrate (mg/L)` = NO3_mgNL,
      `Nitrite (mg/L)` = NO2_mgNL,
      `Ammonium (mg/L)` = NH4_mgNL,
      `Phosphate (mg/L)` = PO4_mgPL,
      `15N of NO3` = `15N_NO3`,
      `18O of NO3`= `18O_NO3`
    )
  
  # Merge the water data frame with GRTF_sites to add the stream name col
  water <- water %>%
    left_join(GRTF_sites %>% select(Site_Name, Stream), by = c("Location" = "Site_Name"))
  site_visits <- site_visits %>%
    left_join(GRTF_sites %>% select(Site_Name, Stream), by = c("Location" = "Site_Name"))
  
#####################    Clean up GRTF data for Join     #####################
  #filter the GRTF data set to only include 
  #sites associated with this project
  GRTF <- GRTF %>%
    filter(Site_ID %in% c(4,5,6,9,10,11,21,22))
  
  #Remove col from GRTF data set that I dont want
  GRTF <- GRTF %>%
    select(-c("No.",
              "Site_ID",
              "Month",
              "Year",
              "Set #",
              "Longitude",
              "Latitidue",
              "Current_Site_Status",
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
              "Air Temp F",
              "Barometric Pressure (mmHG)",
              "Calcium (mg/L)",
              "Magnesium (mg/L)",
              "Time",                      
              "Hardness",
              "Total\r\nPhosphorus (mg/L)",
              "Chlorophyl-a",
              "Ash Free Dry Weight"
              ,"Event"
              #,"Orthophosphate (mg/L)"
              ))
  
  # Merge the GRTF data frame with GRTF_sites to add the stream name col
  GRTF <- GRTF %>%
    left_join(GRTF_sites %>% select(Site_Name, Stream), by = c("Location" = "Site_Name"))
  
##################### Merge water-GRTF data.frames  ###################################
  
  # Add missing columns to water data frame
  missing_cols_GRTF <- setdiff(names(GRTF), names(water))
  water[missing_cols_GRTF] <- NA
  
  # Add missing columns to GRTF data frame
  missing_cols_water <- setdiff(names(water), names(GRTF))
  GRTF[missing_cols_water] <- NA
  
  # Combine the data frames
  all_dissolved <- bind_rows(GRTF, water)
  
####################  add year, month season and development level  ##########
  ##################  data to all_dissolved data.frame #######################
  
  # Define the get_year function
  get_year <- function(date) {
    return(as.numeric(format(date, "%Y")))
  }
  
  # Add a year column to the data frame
  all_dissolved$Year <- sapply(all_dissolved$Date, get_year)
  
  # Add a year column to the data frame
  parcels$Date <- as.Date(parcels$Date)
  parcels$Year <-sapply(parcels$Date, get_year)
  
  # Define a function to categorize months into seasons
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
  all_dissolved$Season <- sapply(all_dissolved$Date, get_season)
  
  # Merge the all_dissolved data frame with GRTF_sites to add the stream name col
  # all_dissolved <- all_dissolved %>%
  #   left_join(GRTF_sites %>% select(Site_Name, Stream), by = c("Location" = "Site_Name"))
  
  # Merge the all_dissolved data frame with GRTF_sites to add the development col
  all_dissolved <- all_dissolved %>%
    left_join(GRTF_sites %>% select(Site_Name, Development), by = c("Location" = "Site_Name"))
  
  # Merge the all_dissolved data frame with GRTF_sites to add the development col
  all_dissolved <- all_dissolved %>%
    left_join(parcels %>% select(Year, SumParcels), by = c("Year" = "Year"))
  all_dissolved$Date <- as.Date(all_dissolved$Date)
  
  
  
  # Calculate mean for Nitrate + Nitrite (mg/L) by Date and Location
  # Calculate the average and add the new column, ensuring proper grouping
  all_dissolved <- all_dissolved %>%
    group_by(Date, Stream) %>%
    mutate(`Avg Nitrate + Nitrite (mg/L)` = mean(`Nitrate + Nitrite (mg/L)`, na.rm = TRUE)) %>%
    ungroup()
  
  
  
  # Rearrange columns to place the new column after Nitrate + Nitrite (mg/L)
  all_dissolved <- all_dissolved %>%
    select(Date, Stream, `Nitrate + Nitrite (mg/L)`, `Avg Nitrate + Nitrite (mg/L)`, everything())
  
  
  
  
  
  
#############   RUN TO HEAR FOR WATER-SUNA ANALYSIS :) #################  
  

  
    
  
  
############################# Create color pallets############################
  
#Assign colors to diffrent development catagorerys  
  color_development <- c("High"="purple", "Medium" = "orange", "Low" = "green")
  color_sunas <- c("West Fork Below Golf"="purple",
                   "South Fork Mouth" = "orange",
                   "Middle Fork Mouth" = "darkorange",
                   "North Fork Mouth" = "green")
  #Create Distinct color pallets for graphs
  color_sites_scale <- c(
    "West Fork Below Golf" = "purple", "West Fork Mouth" = "#DDA0DD", "Middle Fork Below Lake" = "#9370DB",
    "South Fork Mouth" = "orange", "South Fork Ousel" = "#F5761A", "Middle Fork Mouth" = "darkorange",
    "North Fork Above LMR" = "darkgreen", "North Fork Mouth" = "green")
  #


############################  Conti and Leslie nitrate + nitrite box plots and scatter plots   ###########################
#Create box plot and scatter plot with data grouped by developmental category for 
#data from conti and leslie

  #filter all dissolved data set by dates
  leslies_start <-as.Date("2009-01-01")
  leslies_end <- as.Date("2011-01-01")
  conti_start <- as.Date("2023-01-01") # Define your start date
  conti_end <- as.Date("2026-01-01")# Set the end date to today's date
  start_2022 <- as.Date("2022-01-01")
  end_2022 <- as.Date("2024-01-01")
  start_2005 <- as.Date("2005-01-01")
  end_2005 <- as.Date("2024-01-01")
  
  # Filter the data set to only include rows within the specified date range
  conti_data <- all_dissolved %>%
    filter(Date >= conti_start & Date <= conti_end)
  
   # Filter the data set to only include rows within the specified date range
  data_2022 <- all_dissolved %>%
    filter(Date >= start_2022 & Date <= end_2022)
  # Filter the data set to only include rows within the specified date range
  data2005 <- all_dissolved %>%
    filter(Date >= start_2005 & Date <= end_2005)
  #create a data frame for Leslie's data
  leslie_data <- all_dissolved %>%
    filter(Date >= leslies_start & Date <= leslies_end)

  # Jitter plot for leslie_data
  leslie_jitter <- ggplot(data = leslie_data,
                          aes(
                            x = Date,
                            y = `Nitrate + Nitrite (mg/L)`,
                            color = Development
                          )) +
    geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +
    geom_hline(yintercept = 0.3, linetype = "dashed", color = "red", linewidth = 1) +
    scale_y_continuous(name = "Nitrate + Nitrite (mg/L)",
                         #bquote("["*NO[3] + NO[2]*"]" ~ "("*m*g* ~ N ~ L^{-1}*")"
                       limits = c(0,0.8)) +
    scale_x_date(breaks = date_breaks("182.5 days"),
                 labels = date_format("%b %Y"),
                 limits = as.Date(c("2009-01-01", "2011-01-01"))
                 ) +
    scale_color_manual(values = color_development) +
    theme_minimal() +
    labs(#title = "West Fork Gallatin Watershed 2009-2010",
         x = NULL
         # y = "Nitrate + Nitrite (mg/L)")+
         #y = bquote("["*NO[3] + NO[2]*"]" ~ "("*m*g* ~ N ~ L^{-1}*")")
         ) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
      axis.text.y = element_text(size = 18),
      axis.title.x = element_text(size = 20, face = "bold"),
      axis.title.y = element_text(size = 20, face = "bold"),
      plot.title = element_text(size = 20, face = "bold")
    )
  
  # Boxplot for leslie_data
  leslie_boxplot <- ggplot(data = leslie_data,
                           aes(y = `Nitrate + Nitrite (mg/L)`,
                             color = Development,
                             fill = Development))+
    geom_boxplot(color = "black") +  # Set outline color to black
    geom_hline(yintercept = 0.3, linetype = "dashed", color = "red", linewidth = 1) +
    scale_y_continuous(limits = c(0,0.8)) +
    scale_fill_manual(values = color_development) + 
    theme_minimal() +  # Remove gray background
    labs(title = "2006-2008",
         y = "Nitrate + Nitrite (mg/L)")+
    theme(
      legend.position = "none",
      text = element_text(size = 20),
      #axis.title.y = element_blank(),  # Remove y-axis title
      axis.text.x = element_blank(),  # Uncomment to remove x-axis text if needed
      legend.title = element_text(size = 20),
      legend.text = element_text(size = 20)
    )
    
  
  # Combine the jitter and boxplot for leslie_data
  leslie_combined <- leslie_jitter + leslie_boxplot + plot_layout(widths = c(2, 1))
  leslie_combined
  
  
  # Repeat the same for conti_data
  conti_jitter <- ggplot(data = conti_data,
                         aes(
                           x = Date,
                           y = `Nitrate + Nitrite (mg/L)`,
                           color = Development
                         )) +
    geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +
    geom_hline(yintercept = 0.3, linetype = "dashed", color = "red", linewidth = 1) +
    scale_y_continuous(name = "Nitrate + Nitrite (mg/L)",
                         # bquote("["*NO[3] + NO[2]*"]" ~ "("*m*g* ~ N ~ L^{-1}*")"),
                       limits = c(0,0.8)) +
    scale_x_date(breaks = date_breaks("182.5 days"),
                 labels = date_format("%b %Y"),
                 limits = as.Date(c("2023-01-01", "2025-01-01"))
                 ) +
    scale_color_manual(values = color_development) +
    theme_minimal() +
    labs(#title = "West Fork Gallatin Watershed 2023-2025",
         x = NULL
         # ,
         # y = "Nitrate + Nitrite (mg/L)")+
         # y = bquote("["*NO[3] + NO[2]*"]" ~ "("*m*g* ~ N ~ L^{-1}*")")
         ) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
      axis.text.y = element_text(size = 18),
      axis.title.x = element_text(size = 20, face = "bold"),
      axis.title.y = element_text(size = 20, face = "bold"),
      plot.title = element_text(size = 20, face = "bold")
    )
  
  conti_boxplot <- ggplot(data = conti_data,
                           aes(y = `Nitrate + Nitrite (mg/L)`,
                               color = Development,
                               fill = Development
                           )) +
    geom_boxplot(color = "black") +  # Set outline color to black
    geom_hline(yintercept = 0.3, linetype = "dashed", color = "red", linewidth = 1) +
    scale_y_continuous(limits = c(0,0.8)) +
    scale_fill_manual(values = color_development) + 
    theme_minimal() +  # Remove gray background
    labs(title = "2023-2025",
         y = "Nitrate + Nitrite (mg/L)")+
    theme(
      text = element_text(size = 20),
      axis.title.y = element_blank(),  # Remove y-axis title
      axis.text.x = element_blank(),  # Uncomment to remove x-axis text if needed
      legend.title = element_text(size = 20),
      legend.text = element_text(size = 20)
    )
  
  conti_combined <- conti_jitter + conti_boxplot + plot_layout(widths = c(2, 1))
  conti_combined
  
  
  # Combine the leslie and conti plots
  no3_leslie_conti <- leslie_combined / conti_combined
  box_leslie_conti <- leslie_boxplot + conti_boxplot
    # Display the combined no3+no2 plot
  #windows(width = 10, height = 8)
  no3_leslie_conti
  
  #windows(width = 8, height = 4)
  box_leslie_conti
  #
######################## Long term Development and nitrate + nitrite plots ##########################  
  
  
  #graph of development parcel data
  all_parcels <- ggplot(all_dissolved, aes(x = Date, y = SumParcels)) +
    geom_jitter(size = 3) +
    geom_smooth(method = "lm", se = FALSE, color = "black") +
    scale_y_continuous(limits = c(0, 6000))+
    labs(title = 
           "Annual Development of Land Parcels in the
   West Fork Gallatin River Watershed",
         y = "Number of Developed Parcels",
         x = NULL)+
    theme(legend.position = "bottom",
          text = element_text(size = 20))
  all_parcels
    
    #Graph of nitrate + nitrite data across all dates
    all_no3_no2 <- ggplot(all_dissolved,
                           aes(x = Date,
                               y = `Nitrate + Nitrite (mg/L)`,
                               color = Development)) +
      geom_jitter() +
      geom_smooth(method = "lm", se = F, formula = y ~ x, show.legend = T) +
      stat_poly_eq(aes(label = paste(..eq.label.., ..rr.label.., sep = "~~~")),
                   formula = y ~ x,
                   parse = TRUE,
                   label.x.npc = "right",
                   label.y.npc = "top") +
      # stat_cor(method = "pearson", aes(color = Location), position = "identity",
      #          p.accuracy = 0.01, hide.ns = TRUE) +
      labs(y = "Nitrate + Nitrite (mg/L)",
           x = NULL) +
      # title = 
      #      "Annual trends of Nitrate + Nitrate in the West Fork Gallatin
      #    River Watershed and Number Developed Parcels Data",
      
      scale_color_manual(values = color_development) +
      scale_y_continuous(limits = c(0, 1)) +
      theme(
        legend.position = "top",  # Move legend to the top
        legend.justification = "left",  # Adjust justification to the right
        axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.x = element_text(size = 18, face = "bold"),
        axis.title.y = element_text(size = 18, face = "bold"),
        plot.title = element_text(size = 16, face = "bold")
      )
    
    all_no3_no2
    
###################### Create double y axis graphs of development and nitrite + nitrite ##################################
      # Scaling factor to match the range of the two y-axes
    scale_factor <- 6000 / 1  # max(all_parcels) / max(high_no3_no2)
    
    #Filter all dissolved data set to only include high development sites
  high_dissolved <- all_dissolved %>%
    filter(Development %in% c("High"))
  high_dissolved_winter <- high_dissolved %>%
    filter(Season %in% c("Winter"))
    
  # Assuming high_dissolved and all_dissolved are your data frames
  combined_highN_parcels <- ggplot() +
    geom_jitter(data = high_dissolved,
                aes(x = Date, y = SumParcels), size = 3) +
    # geom_smooth(data = high_dissolved,
    #             aes(x = Date, y = SumParcels),
    #             #method = "lm",
    #             se = FALSE, color = "black") +
    geom_jitter(data = high_dissolved,
                aes(x = Date, y = `Nitrate + Nitrite (mg/L)` * scale_factor, color = Development), size = 3) +
    # geom_smooth(data = high_dissolved,
    #             aes(x = Date, y = `Nitrate + Nitrite (mg/L)` * scale_factor, color = Development),
    #             method = "lm",
    #             se = FALSE, formula = y ~ x, show.legend = TRUE) +
    scale_y_continuous(
      name = "Sum of Developed Parcels",
      limits = c(0, 6000),
      sec.axis = sec_axis(~ . / scale_factor, name = "Nitrate + Nitrite (mg/L)",
                          breaks = seq(0, 1, by = 0.1))) +
    labs(
      x = NULL
    ) +
    scale_color_manual(
      values = c(
        "Number of Parcels" = "black", color_development
      ),
      labels = c("West Fork Mouth", levels(high_dissolved$Development))
    ) +
    theme(
      legend.position = c(0.05, 0.95),  # Adjust the position to the upper left corner
      legend.justification = c(0, 1),  # Justify the legend inside the plot area
      axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
      axis.text.y = element_text(size = 18),
      axis.title.x = element_text(size = 24, face = "bold"),
      axis.title.y = element_text(size = 24, face = "bold"),
      axis.title.y.right = element_text(color = "purple"),  # Secondary Y axis title color
      #plot.title = element_text(size = 16, face = "bold"),
      text = element_text(size = 22)
    )
  #windows(width = 7, height = 7)
  combined_highN_parcels
    
    
    #year 2000 to current data only
    
    #Filter all dissolved data set to only include high development sites
    high2005_dissolved <- data2005 %>%
      filter(Development %in% c("High"))
  
    
    combined_2005N_parcels <- ggplot() +
      geom_jitter(data = high2005_dissolved,
                  aes(x = Date, y = `Nitrate + Nitrite (mg/L)` * scale_factor, color = Development), size = 3) +
      geom_smooth(data = high2005_dissolved,
                  aes(x = Date, y = `Nitrate + Nitrite (mg/L)` * scale_factor, color = Development),
                  method = "lm", se = FALSE, formula = y ~ x, show.legend = TRUE) + 
      scale_color_manual(values = color_development) +
      
      new_scale_color() +  # Add a new color scale
      
      geom_jitter(data = high2005_dissolved,
                  aes(x = Date, y = SumParcels), size = 3) +
      geom_smooth(data = high2005_dissolved,
                  aes(x = Date, y = SumParcels),
                  method = "lm", se = FALSE, color = "black") +
      
      scale_y_continuous(
        name = "Number of Developed Parcels",
        limits = c(0, 6000),
        sec.axis = sec_axis(~ . / scale_factor, name = "Nitrate + Nitrite (mg/L)",
                            breaks = seq(0, 1, by = 0.1))) +
      labs(
        x = NULL
      ) +
      
      scale_color_manual(values = c("black"), 
                         labels = c("Number of Parcels"),
                         name = "") +
      
      theme(
        legend.position = "top",  # Move legend to the top
        legend.justification = "left",  # Adjust justification to the right  
        axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
        axis.text.y = element_text(size = 18),
        axis.title.x = element_text(size = 24, face = "bold"),
        axis.title.y = element_text(size = 24, face = "bold"),
        axis.title.y.right = element_text(color = "purple"),  # Secondary Y axis title color
        #plot.title = element_text(size = 16, face = "bold"),
        text = element_text(size = 22)
      )
    
    #windows(width = 6, height = 6)
    combined_2005N_parcels

#Create scatter plot of data grouped by developmental category
#windows(width = 8, height = 6)
ggplot(data = all_dissolved,
       aes(
         x = Date,
         y = `Nitrate + Nitrite (mg/L)`,
         group = Development,
         color = Development
       )) +
    geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
  scale_x_date(breaks = date_breaks("1 year"), labels = date_format("%Y")) +
  scale_color_manual(values = color_development) +
  theme_minimal() +
  labs(title = 
  "West Fork Gallatin Watershed 
   Nitrate + Nitrite data over time",
       x = "Time", y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
    axis.text.y = element_text(size = 18),
    axis.title.x = element_text(size = 18, face = "bold"),
    axis.title.y = element_text(size = 18, face = "bold"),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 16)
  )



#################### Annual seasonal varriation in nitrate +nitire plots #########################
#filter all dissolved data set by dates
gardner_start <-as.Date("2005-08-01")
gardner_end <- as.Date("2007-10-01")
conti_high_start <- as.Date("2023-08-01")
conti_high_end <- as.Date("2025-10-01")
# Filter the data set to only include rows within the specified date range
gardner_data <- all_dissolved %>%
  filter(Date >= gardner_start & Date <= gardner_end)
#filter gardner data to only WFGR_Mouth, SFWF_Mouth, and NFWF_Mouth
gardner_data <- gardner_data %>%
  filter(Location %in% c("WFGR_Mouth", "SFWF_Mouth", "NFWF_Mouth"))

#create Gardner data frame that just looks at the WF_Mouth Site
gardner_high <- gardner_data %>%
  filter((Location == "WFGR_Mouth"))

# Filter the data set to only include rows within the specified date range
conti_high <- all_dissolved %>%
  filter(Date >= conti_high_start & Date <= conti_high_end)
conti_high <- conti_high %>%
  filter((Location == "WFGR_BlwGolf"))


# Add 19 years to the Date column
library(lubridate)
conti_high$`Predicted Date` <- conti_high$Date %>% ymd() %>% `-`(years(18))

#add the the predicted nitrate+nitrate col calculated from long term trends
high_int <- 0.000217
high_slope <- 0.0000132
date_2005 <- as.numeric(as.Date("2005-09-01"))
date_2024 <- as.numeric(as.Date("2024-09-01"))
date_dif <- date_2024 - date_2005
no3_converson_factor <- high_int + high_slope*(date_2024)



gardner_high$`Predicted Nitrate + Nitrite (mg/L)`<- gardner_high$`Nitrate + Nitrite (mg/L)`+ no3_converson_factor

#Graph of nitrate + nitrite data across all dates
library(ggnewscale)

gardner_seaonsal <- ggplot() +
  geom_jitter(data = gardner_data,
              aes(x = Date,
                  y = `Nitrate + Nitrite (mg/L)`,
                  color = Development)) +
  geom_line(data = gardner_data,
            aes(x = Date,
                y = `Nitrate + Nitrite (mg/L)`,
                color = Development)) +
  scale_color_manual(values = color_development) +
  new_scale_color() +  # Add a new color scale
  # geom_smooth(data = gardner_high,
  #             aes(x = Date,
  #                 y = `Predicted Nitrate + Nitrite (mg/L)`,
  #                 color = "Predicted")) +
  # # geom_line(data = gardner_high,
  # #           aes(x = Date,
  # #               y = `Predicted Nitrate + Nitrite (mg/L)`,
  # #               color = "Predicted")) +
  # # geom_jitter(data = gardner_high,
  # #             aes(x = Date,
  # #                 y = `Predicted Nitrate + Nitrite (mg/L)`,
  # #                 color = "Predicted")) +
  geom_jitter(data = conti_high,
              aes(x = `Predicted Date`,
                  y = `Avg Nitrate + Nitrite (mg/L)`,
                  color = "Actual")) +
  scale_color_manual(values = c("Predicted" = "#9370DB", "Actual" = "black"),
                     labels = c("Predicted" = "High sites prediction",
                                "Actual" = "High sites today"),
                     name = "2023-2025:") +
  labs(y = "Nitrate + Nitrite (mg/L)",
       x = NULL) +
  scale_y_continuous(limits = c(0,1) ,breaks = seq(0, 1, by = 0.1)) +
  theme(
    legend.position = "bottom",  # Move legend to the top
    legend.justification = "left",  # Adjust justification to the right  
    axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
    axis.text.y = element_text(size = 18),
    axis.title.x = element_text(size = 22, face = "bold"),
    axis.title.y = element_text(size = 22, face = "bold"),
    #plot.title = element_text(size = 16, face = "bold"),
    text = element_text(size = 20)
  )

#windows(width = 11.2, height = 7)
gardner_seaonsal



#






################################   Chloride by Nitrate plots    ################
#windows(width = 8, height = 6)
# Assuming 'data' is your data.frame with the required data
  ggplot(data = all_dissolved,
       aes(
         x = `Chloride (mg/L)`,
         y = `Nitrate + Nitrite (mg/L)`,
         group = Development,
         color =Development
       )) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
  scale_x_continuous(name = "Chloride (mg/L)") +
  scale_color_manual(values = color_development) +
  theme_minimal() +
    labs(title = "West Fork Gallatin Watershed data between 2009-2025 ",
         x = "Chloride (mg/L)",
         y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
      axis.text.y = element_text(size = 18),
      axis.title.x = element_text(size = 18, face = "bold"),
      axis.title.y = element_text(size = 18, face = "bold"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16)
    )
#
########################     Isotope Plots ##############################
  
  # Create the iso_data data frame by filtering out rows with NA in the `15N of NO3` column
  iso_data <- all_dissolved %>%
    filter(!is.na(`15N of NO3`))
  
  #crate isotope plot
  del15N_No3 <- ggplot() +
    geom_jitter(data = iso_data, 
                aes(x = `Nitrate (mg/L)`, 
                    y = `15N of NO3`, 
                    color = Development, 
                    group = Development),
                alpha = 0.5, size = 4) +  # Add jitter with some transparency
    stat_smooth(method = "nls",
                formula = y ~ a * exp(b * x),
                method.args = list(start = list(a = 1, b = 0.1)),  # Provide starting values
                data = iso_data,
                aes(x = `Nitrate (mg/L)`,
                    y = `15N of NO3`,
                    color = Development)) +
    # geom_smooth(data = iso_data,
    #             aes(x = `Nitrate (mg/L)`,
    #                 y = `15N of NO3`,
    #                 color = Development)) +
    scale_color_manual(values = color_development) +
    new_scale_color() +  # Add a new color scale
    geom_hline(aes(yintercept = -2, color = "Precipitation"), linetype = "dashed", size = 1) +
    geom_hline(aes(yintercept = 12, color = "Wastewater"), linetype = "dashed", size = 1) +
    geom_hline(aes(yintercept = 2, color = "Geologic"), linetype = "dashed", size = 1) +
    scale_color_manual(values = c("Precipitation" = "brown",
                                  "Wastewater" = "black",
                                  "Geologic" = "gray"), 
                       # labels = c("Predicted" = "High Prediction",
                       #            "Actual" = "High Actual"),
                       name = "Isotope Endmembers") +
    theme_minimal() +
    labs(
      #title = "West Fork Gallatin Watershed data between 2009-2025",
      y = expression(delta^15 * N ~ of ~ NO[3] ~ (plain("\u2030"))),
      x = bquote(NO[3] ~ "("*mg* ~ N ~ L^{-1}*")")
    ) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1, size = 18),
      axis.text.y = element_text(size = 18),
      axis.title.x = element_text(size = 18, face = "bold"),
      axis.title.y = element_text(size = 18, face = "bold"),
      legend.title = element_text(size = 18),
      legend.text = element_text(size = 16)
    )
  #windows(height = 6, width = 6)
  del15N_No3                    
  

#
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
    
#Practice with Plotly 
    
  practiceplot <- ggplot(data = noBlanks_dionex,
         aes(
           x = `chloride_mg/L`,
           y = nitrate,
           group = stream,
           color = stream#,
           #shape = stream
         )) +
    geom_point()
    theme_minimal() +
    labs(x = "Chloride (mg/L)", y = "nitrate")
  
ggplotly(practiceplot)
    
    
    
# windows(width = 8, height = 6)
# # Assuming 'data' is your data.frame with the required data
# ggplot(data = conti_data,
#        aes(
#          x = Date,
#          y = `Nitrate + Nitrite (mg/L)`,
#          group = Stream,
#          color = Stream
#        )) +
#   
#   geom_point() +
#   geom_line()+
#   scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   scale_x_date(breaks = date_breaks("14 days"), labels = date_format("%b %Y")) +
#   scale_color_manual(values = color_sites_scale)+
#   theme_minimal() +
#   labs(x = "Time", y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))







############## Code Grave Yard          #####################################
#     # #Create a stream col with the site names used in this project
#   # GRTF <- GRTF %>%
#   #   left_join(GRTF_sites %>% select(Site_ID, stream), by = "Site_ID")
#   
#   
#   # # Read the Chloride data from the WaterData sheet in the siteVisits.xlsx workbook
#   # dionex <- read_excel(path = "./03_incremental/siteVisits.xlsx", sheet = "dionex")
#   # # Read the nitrate, nitrite, ammonia, and phosphate data from the WaterData sheet in the siteVisits.xlsx workbook
#   # seal <- read_excel(path = "./03_incremental/siteVisits.xlsx", sheet = "seal")
#   
# 
# #########################   Process Dionex   #################################
#   # #make sure date is POSIxct
#   # as.POSIXct(dionex$date,
#   #            format = "%Y-%m-%d",
#   #            tz = "MST"
#   # )
#   
#   # Define the mapping of streams to development levels
#   development_mapping <- c(
#     "West Fork Below Golf" = "High", "West Fork Mouth" = "High", "Middle Fork Below Lake" = "High",
#     "South Fork Mouth" = "Medium", "South Fork Ousel" = "Medium", "Middle Fork Mouth" = "Medium",
#     "North Fork Above LMR" = "Low", "North Fork Mouth" = "Low"
#   )
#   
#   # Add the development column to the data frame
#   dionex <- dionex %>%
#   mutate(development = development_mapping[stream])
#   
#   # #remove blanks from data set
#   # noBlanks_dionex <- dionex %>%
#   # filter(type %in% c("Normal"))
#   
#   
# ##########################   Process seal     ################################
#   # #make sure date is POSIxct
#   # as.POSIXct(seal$date,
#   #            format = "%Y-%m-%d",
#   #            tz = "MST"
#   # )
#   
#   # Add the development column to the data frame
#   seal <- seal %>%
#     mutate(development = development_mapping[stream])
#   
#   # #remove blanks from data set
#   # noBlanks_seal <- seal %>%
#   #   filter(type %in% c("Normal"))
#   
# ##########################   Process all_disolved ############################
#   # Merge the data frames on stream and date columns
#   all_dissolved <- merge(noBlanks_seal, noBlanks_dionex[, c("stream", "date", "chloride_mg/L")],
#                        by = c("stream", "date"), all.x = TRUE)
#   
#     # List of columns to convert from µg/L to mg/L
#   cols_to_convert <- c("NO2_ug_N/L", "NO3+NO2_ugN/L", "PO4_ugP/L", "NH4_ugN/L")
#   
#   # Convert the specified columns and rename them
#   all_dissolved <- all_dissolved %>%
#     mutate(across(all_of(cols_to_convert), ~ as.numeric(as.character(.)) / 1000, .names = "mg_{col}"))
#   
#   # Remove the specified columns
#   all_dissolved <- all_dissolved %>%
#     select(-c("NO2_ug_N/L", "NO3+NO2_ugN/L", "PO4_ugP/L", "NH4_ugN/L", "NO3_mgN/L", "...10"))
#   
#   # Rename specific columns
#   all_dissolved <- all_dissolved %>%
#     rename(
#       NO2_mgNL = mg_NO2_ug_N/L,
#       NO3_NO2_mgNL = mg_NO3+NO2_ugN/L,
#       PO4_mgPL = mg_PO4_ugP/L,
#       NH4_mgNL = mg_NH4_ugN/L
#     )
#  
#   
#   # Add the development column to the data frame
#   all_dissolved <- all_dissolved %>%
#     mutate(development = development_mapping[stream])
#   
#   #make sure date is POSIxct
#   as.POSIXct(all_dissolved$date,
#              format = "%Y-%m-%d",
#              tz = "MST"
#   )
#   
#   #remove blanks from data set
#   all_dissolved <- all_dissolved %>%
#     filter(type %in% c("Normal"))
#   
#   # Ensure the date column is in Date format
#   all_dissolved$date <- as.Date(all_dissolved$date)
#   
#   #Filter dionex data set
#   Dionex_suna_sites <- all_dissolved %>%
#     filter(stream %in% c("South Fork Mouth",
#                          "West Fork Below Golf",
#                          "Middle Fork Mouth",
#                          "North Fork Mouth" ))
########################### leslie No3 and Conti NO3 ######
#   #windows(width = 8, height = 6)
# leslie_no3 <- ggplot(data = leslie_data,
#        aes(
#          x = Date,
#          y = `Nitrate + Nitrite (mg/L)`,
#          group = Development,
#          color = Development
#        )) +
#   geom_boxplot() +
#   geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
#   geom_hline(yintercept = 0.3, linetype = "dashed", color = "red") +
#   scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")"),
#                      limits = c(0,1)) +
#   scale_x_date(breaks = date_breaks("90 days"), labels = date_format("%b %Y")) +
#   scale_color_manual(values = color_development) +
#   theme_minimal() +
#   labs(title = 
#          "West Fork Gallatin Watershed 2009-2010",
#        x = "Time", y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1, size = 16),
#     axis.text.y = element_text(size = 14),
#     axis.title.x = element_text(size = 16, face = "bold"),
#     axis.title.y = element_text(size = 16, face = "bold"),
#     legend.title = element_text(size = 16),
#     legend.text = element_text(size = 16)
#   )
# 
# conti_no3 <- ggplot(data = conti_data,
#        aes(
#          x = Date,
#          y = `Nitrate + Nitrite (mg/L)`,
#          group = Development,
#          color = Development
#        )) +
#   geom_boxplot() +
#   geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
#   geom_hline(yintercept = 0.3, linetype = "dashed", color = "red") +
#   scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")"),
#                      limits = c(0,1)) +
#   scale_x_date(breaks = date_breaks("90 days"), labels = date_format("%b %Y")) +
#   scale_color_manual(values = color_development) +
#   theme_minimal() +
#   labs(title = 
#          "West Fork Gallatin Watershed 2024-2025",
#        x = "Time", y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
#   theme(
#     axis.text.x = element_text(angle = 45, hjust = 1, size = 16),
#     axis.text.y = element_text(size = 14),
#     axis.title.x = element_text(size = 16, face = "bold"),
#     axis.title.y = element_text(size = 16, face = "bold"),
#     legend.title = element_text(size = 16),
#     legend.text = element_text(size = 16)
#   )
# 
# # Combine the no3+no2 plots
# no3_leslie_conti <- leslie_no3 / conti_no3
# 
# # Display the combined no3+no2 plot 
# windows(width = 12, height = 14)
# no3_leslie_conti