rm(list = ls())
library(readxl)
library(dplyr)
library(ggplot2)
library(patchwork)
library(plotly)
library(scales)
#######################   Read in excel data             #######################

 algae <- read_excel(path = "./03_incremental/Raw_Conti_data.xlsx", sheet = "algae")
 sites_key <- read_excel(path = "./03_incremental/Raw_Conti_data.xlsx", sheet = "sites_key")

#######################   Create algae data frame        #######################
 # Add the stream column to the algae data frame
 algae <- algae %>%
   left_join(sites_key %>% select(Site_name, Stream), by = "Site_name")
 
# Define the get_year function
get_year <- function(Date) {
  return(as.numeric(format(Date, "%Y")))
}

# Add a year column to the data frame
algae$Year <- sapply(algae$Date, get_year)

# Define a function to categorize months into seasons
get_season <- function(Date) {
  month <- as.numeric(format(Date, "%m"))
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
algae$Season <- sapply(algae$Date, get_season)

# Define the mapping of streams to development levels
development_mapping <- c(
  "West Fork Below Golf" = "High", "West Fork Mouth" = "High", "Middle Fork Below Lake" = "High",
  "South Fork Mouth" = "Medium", 
  # "South Fork at Ousel" = "Medium",
  "South Fork Ousel"= "Medium",
  "Middle Fork Mouth" = "Medium",
  "North Fork Above LMR" = "Low",
  "North Fork Mouth" = "Low"
)
# Add the development column to the data frame
algae<- algae %>%
  mutate(Development = development_mapping[Stream])

# Convert the date column to Date type
algae$Date <- as.Date(algae$Date)

#######################   Create AFDM Data Frame         #######################
#filter algae to look at only AFDM components 
AFDM <- algae %>%
select(- c("Chl_a_id",                 
           "Number_of_chl_a_subsamples",
           "Volume_of_solvent(mL)",
           "Chlorophyl-a (ug/L)",
           "Pheophytin(ug/L)",
           "Isotope_tin_id",
           "Isotope _filter_weight(mg)", 
           "Number_of_isotope_subsamples",
           "Algae_mass_(mg)",
           "Mass_of_C_(ug)",              
           "C%_by_mass",
           "Mass_of_N(ug)",
           "N%_by_mass",                  
           "13C_organic",
           "15N_organic"))
# Add the DM(mg) column
AFDM <- AFDM %>%
  mutate(`DM(mg)` = `Total_dry_mass(mg)` - `AFDM_filter_weight(mg)`)
# Add the AFDM(mg) column
AFDM <- AFDM %>%
  mutate(`AFDM(mg)` = `Total_dry_mass(mg)` - `Total_ashed_mass(mg)`)
# Add the organic matter percent (OM%) column
AFDM <- AFDM %>%
  mutate(`OM%` = `AFDM(mg)`/`DM(mg)` * 100)
# Add the total biomass column
AFDM <- AFDM %>%
  mutate( `Total_biomass(mg)` =
            ((`Sample_volume(ml)`)
             /
               (`Volume_of_subsample(ml)`*`Number_of_ AFDM_subsamples`))
          *
            `AFDM(mg)`
  )
# Add the total areal biomass (mg/cm^2) column
AFDM <- AFDM %>%
  mutate( `Area_biomass(mg/cm^2)` =
              `Total_biomass(mg)`
              *
                ((`Sample_volume(ml)`)
                 /
                   (`Volume_of_subsample(ml)`*`Number_of_ AFDM_subsamples`))
              *
                (1/(`Template_size(cm^2)`*`Number_of_templates`))
  )

AFDM_processed <- AFDM %>%
  select( c("Collector",
            "Date",
            "Stream",
            "Year",          
            "Season",
            "Development",
            "DM(mg)",                    
            "AFDM(mg)",
            "OM%",
            "Total_biomass(mg)",         
            "Area_biomass(mg/cm^2)")
  )

#######################   Create data filtration         #######################
# Filter data set by dates
# Define your start and end dates
leslies_start <-as.Date("2005-01-01")
leslies_end <- as.Date("2010-04-01")

conti_start <- as.Date("2024-01-01")
conti_end <- as.Date("2026-01-01")

#Filter the data set to only include rows within the specified date range

  #Filter by collection date 
AFDM_conti <- AFDM_processed %>%
  filter(Date >= conti_start & Date <= conti_end)
AFDM_leslie <- AFDM_processed %>%
  filter(Date >= leslies_start & Date <= leslies_end)

  #filter by seasons
winter_AFDM <- AFDM_processed %>%
  filter(Season == "Winter")
fall_AFDM <- AFDM_processed %>% 
  filter(Season == "Fall")

#filter AFDM to 2025 winter data only 
AFDM_conti_winter <- winter_AFDM %>%
  filter(Date >= conti_start & Date <= conti_end)
#filter AFDM to fall data only 
AFDM_conti_fall <- fall_AFDM %>%
  filter(Date >= conti_start & Date <= conti_end)
#filter AFDM to 2025 winter data only 
AFDM_leslie_winter <- winter_AFDM %>%
  filter(Date >= leslies_start & Date <= leslies_end)
# Remove the 'notes' column, filter to 2025 data only, and omit NA values
# algae_water_conti <- algae_water %>%
#   mutate(Date = as.Date(Date)) %>%
#   filter(Date >= conti_start & Date <= conti_end) %>%
#   na.omit()

###################          create color formatting for plots #################
color_development <- c("High"="purple", "Medium" = "#FF7518", "Low" = "green")
collector_color <- c("leslie" = "green", "conti" = "purple")
color_sunas <- c("West Fork Below Golf"="purple",
                 "South Fork Mouth" = "#FF7518",
                 "Middle Fork Mouth" = "#FFA500",
                 "North Fork Mouth" = "green")
#Create Distinct color pallets for graphs
color_sites_scale <- c(
  "West Fork Below Golf" = "purple", "West Fork Mouth" = "#DDA0DD", "Middle Fork Below Lake" = "#9370DB",
  "South Fork Mouth" = "#FF7518", "South Fork Ousel" = "#CC5500", "Middle Fork Mouth" = "#FFA500",
  "North Fork Above LMR" = "darkgreen", "North Fork Mouth" = "green")
#############################  Create plots  ###########################
#Jitter Box plot of AFDM in Winter between 2006-2005
#windows(width = 8, height = 6)
ggplot(data = winter_AFDM,
       aes(
         x = factor(Year),  # Convert year to a factor
         y = `Area_biomass(mg/cm^2)`,
         group = Year,  # Specify the group aesthetic
         color = factor(Year)  # Convert year to a factor for color
       )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_viridis_d() +  # Use a viridis discrete color scale
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "none"  # Remove the legend
  ) +
  labs(y = bquote("Areal Biomass" ~ "("*mg* ~ cm^{-2}*")"),  # Corrected y-axis label
       color = NULL,# Remove the legend title
       title = "Winter")#Add title


#Create Jitter plot of winter AFDM data looking between 2006-2025
#windows(width = 8, height = 6)
ggplot(data = winter_AFDM,
       aes(
         x = factor(Year),  # Convert year to a factor
         y = `Area_biomass(mg/cm^2)`,
         group = Development,  # Specify the group aesthetic
         color = Development  # Convert year to a factor for color
       )) +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_manual(values = color_development) +  # Use the development color scale
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "bottom" , # Move the legend to the bottom
  ) +
  labs(y = bquote("Areal Biomass" ~ "("*mg* ~ cm^{-2}*")"),  # Corrected y-axis label
       color = "Development
       Influence",# Remove the legend title
       title = "Winter")#Add title

# #Create Jitter plot of winter areal biomass data and N data between 2006-2025
# windows(width = 8, height = 6)
# ggplot(data = algae_water,
#        aes(
#          x = `NO3+NO2_ugN/L`,
#          y = `area_biomass(mg/cm^2)`,
#          group = development,
#          color = development
#        )) +
#   geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +
#   scale_color_manual(values = color_development) +
#   theme_minimal() +
#   theme(
#     text = element_text(size = 14),
#     axis.title = element_text(size = 16),
#     axis.text = element_text(size = 14),
#     legend.title = element_text(size = 14),
#     legend.text = element_text(size = 12),
#     legend.position = "bottom"
#   ) +
#   labs(y = bquote("Areal Biomass" ~ "("*mg* ~ cm^{-2}*")"),
#        x = "Nitrate + Nitrite ug/L",
#        color = "Development Influence",
#        title = "Fall 2024")


#Jitter Box plot of areal biomass between development contribution for Winter 2025 data
windows(width = 8, height = 6)
areal_biomass_winter <- ggplot(data = AFDM_conti_winter,
       aes(
         x = Development,  # Convert year to a factor
         y = `Area_biomass(mg/cm^2)`,
         group = Development,  # Specify the group aesthetic
         color = Stream  # Convert year to a factor for color
       )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_manual(values = color_sites_scale) +  # Use the development color scale
  scale_y_continuous(limits = c(0, 125)) +  # Set y scale limits
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "bottom" , # Move the legend to the bottom
  ) +
  labs(y = bquote("Areal Biomass" ~ "("*mg* ~ cm^{-2}*")"),  # Corrected y-axis label
       color = "Development
       Influence",# Remove the legend title
       title = "2025 Winter")#Add title
areal_biomass_winter

#Jitter Box plot of areal biomass between development contribution for Winter 2025 data
windows(width = 8, height = 6)
areal_biomass_winter_leslie <- ggplot(data = AFDM_leslie_winter,
                               aes(
                                 x = Development,  # Convert year to a factor
                                 y = `Area_biomass(mg/cm^2)`,
                                 group = Development,  # Specify the group aesthetic
                                 color = Stream  # Convert year to a factor for color
                               )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_manual(values = color_sites_scale) +  # Use the development color scale
  scale_y_continuous(limits = c(0, 125)) +  # Set y scale limits
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "bottom" , # Move the legend to the bottom
  ) +
  labs(y = bquote("Areal Biomass" ~ "("*mg* ~ cm^{-2}*")"),  # Corrected y-axis label
       color = "Development
       Influence",# Remove the legend title
       title = "2006 Winter")#Add title
areal_biomass_winter_leslie

#Jitter Box plot of % Organic matter between development contribution for Winter 2025 data
#windows(width = 8, height = 6)
OM_winter <- ggplot(data = AFDM_conti_winter,
       aes(
         x = Development,  # Convert year to a factor
         y = `OM%`,
         group = Development,  # Specify the group aesthetic
         color = Stream  # Convert year to a factor for color
       )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_manual(values = color_sites_scale) +  # Use the development color scale
  scale_y_continuous(limits = c(0, 80)) +  # Set y scale limits
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "bottom" , # Move the legend to the bottom
  ) +
  labs(y = bquote("% Organic Matter"),  # Corrected y-axis label
       color = "Development
       Influence",# Remove the legend title
       title = "2025 Winter")#Add title
OM_winter

#Jitter Box plot of % Organic matter between development contribution for Winter 2025 data
#windows(width = 8, height = 6)
OM_winter_leslie <- ggplot(data = AFDM_leslie_winter,
                    aes(
                      x = Development,  # Convert year to a factor
                      y = `OM%`,
                      group = Development,  # Specify the group aesthetic
                      color = Stream  # Convert year to a factor for color
                    )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  scale_color_manual(values = color_sites_scale) +  # Use the development color scale
  scale_y_continuous(limits = c(0, 80)) +  # Set y scale limits
  theme_minimal() +
  theme(
    text = element_text(size = 14),  # Increase the base font size
    axis.title.x = element_blank(),  # Remove the x-axis title
    axis.title = element_text(size = 16),  # Increase the axis titles font size
    axis.text = element_text(size = 14),  # Increase the axis text font size
    legend.title = element_text(size = 14),  # Increase the legend title font size
    legend.text = element_text(size = 12),  # Increase the legend text font size
    legend.position = "bottom" , # Move the legend to the bottom
  ) +
  labs(y = bquote("% Organic Matter"),  # Corrected y-axis label
       color = "Development
       Influence",# Remove the legend title
       title = "2006 Winter")#Add title
OM_winter_leslie

# Combine the AFDM plots
AFDM_conti_plot <- areal_biomass_winter / OM_winter

# Combine the AFDM plots
AFDM_leslie_plot <- areal_biomass_winter_leslie / OM_winter_leslie

Bio_leslie_conti <- areal_biomass_winter_leslie / areal_biomass_winter


# Display the combined AFDM plot 
#windows(width = 16, height = 14)
AFDM_conti_plot

# Display the combined AFDM plot 
#windows(width = 16, height = 14)
AFDM_leslie_plot

# Display the combined AFDM plot 
#windows(width = 16, height = 14)
Bio_leslie_conti

