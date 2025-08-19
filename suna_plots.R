
###########################################Plot Nitrate data over time###################################
library(ggplot2)
library(scales) # for date formatting
library(patchwork) #for combind graphs
library(dplyr)
library(ggnewscale)
library(purrr)
library(ggpmisc)

#create color scale
color_sunas <- c("West Fork Below Golf"="purple",
                 "South Fork Mouth" = "#FF7518",
                 "Middle Fork Mouth" = "#FFA500",
                 "North Fork Mouth" = "green")

# nitrate by time plot of suna data
windows(width = 8, height = 6)
ggplot(data = suna,
       aes(
         x = time_MST,
         y = nitrate_proc_mgL,
         group = Stream,
         color = Stream
       )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "All SUNA data",
    #x = "Time",
    x = NULL,
       y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# nitrate by time plot of suna data 
#for summer data
summer_suna <- ggplot(data = suna_summer,
                         aes(
                           x = time_MST,
                           y = nitrate_proc_mgL,
                           group = Stream,
                           color = Stream
                         )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "Summer SUNA data",
       #x = "Time",
       x = NULL, # Remove x-axis label
       y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
 windows(width = 8, height = 6) 
summer_suna


# nitrate by time plot of suna data 
#for fall
fall_suna <- ggplot(data = suna_fall,
                       aes(
                         x = time_MST,
                         y = nitrate_proc_mgL,
                         group = Stream,
                         color = Stream
                       )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "Fall SUNA data",
       #x = "Time",
       x = NULL, # Remove x-axis label
       y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
 windows(width = 8, height = 6) 
fall_suna


# nitrate by time plot of suna data 
#for winter
winter_suna <- ggplot(data = suna_winter,
                         aes(
                           x = time_MST,
                           y = nitrate_proc_mgL,
                           group = Stream,
                           color = Stream
                         )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "Winter SUNA data",
       #x = "Time",
       x = NULL, # Remove x-axis label
       y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
 windows(width = 8, height = 6) 
 winter_suna

# nitrate by time plot of suna data 
#for spring
spring_suna <- ggplot(data = suna_spring,
                      aes(
                        x = time_MST,
                        y = nitrate_proc_mgL,
                        group = Stream,
                        color = Stream
                      )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "Spring SUNA data",
       #x = "Time",
       x = NULL, # Remove x-axis label
       y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
 windows(width = 8, height = 6) 
spring_suna

# # Combine the suna seasonal plot
# suna_plot <- summer_suna / fall_suna / winter_suna / spring_suna
#   # Display the combined suna seasonal plot 
# 
# #windows(width = 16, height = 14)
# #suna_plot



################################## remove data from suna 1291 ##################
# nitrate by time plot of suna data
#with out data from 1291
windows(width = 8, height = 6)
rm_1291 <- ggplot(data = suna_rm_1291,
       aes(
         x = time_MST,
         y = nitrate_proc_mgL,
         group = Stream,
         color = Stream
       )) +
  geom_line() +
  geom_point() +
  scale_color_manual(values = color_sunas) +  # Use the  color suna scale
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
                     limits = c(0, 0.8)) +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
  theme_minimal() +
  labs(title = "SUNA data W/O SUNA #1291",
       #x = "Time",
       x = NULL, # Remove x-axis label
    y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
rm_1291


# nitrate by time plot of suna data 
#with out data from 1291 for summer
# windows(width = 8, height = 6)
# summer_rm_1291 <- ggplot(data = suna_summer_rm,
#                        aes(
#                          x = time_MST,
#                          y = nitrate_proc_mgL,
#                          group = Stream,
#                          color = Stream
#                        )) +
#   geom_line() +
#   geom_point() +
#   scale_color_manual(values = color_sunas) +  # Use the  color suna scale
#   scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
#                      limits = c(0, 0.8)) +
#   scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
#   theme_minimal() +
#   labs(title = "Summer SUNA data W/O 1291",
#        #x = "Time",
#        x = NULL, # Remove x-axis label
#        y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# summer_rm_1291
# 
# # nitrate by time plot of suna data 
# #with out data from 1291 for fall
# windows(width = 8, height = 6)
# fall_rm_1291 <- ggplot(data = suna_fall_rm,
#        aes(
#          x = time_MST,
#          y = nitrate_proc_mgL,
#          group = Stream,
#          color = Stream
#        )) +
#   geom_line() +
#   geom_point() +
#   scale_color_manual(values = color_sunas) +  # Use the  color suna scale
#   scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
#                      limits = c(0, 0.8)) +
#   scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
#   theme_minimal() +
#   labs(title = "Fall SUNA data W/O 1291",
#        #x = "Time",
#        x = NULL, # Remove x-axis label
#     y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# fall_rm_1291
# 
# # nitrate by time plot of suna data 
# #with out data from 1291 for winter
# windows(width = 8, height = 6)
# winter_rm_1291 <- ggplot(data = suna_winter_rm,
#        aes(
#          x = time_MST,
#          y = nitrate_proc_mgL,
#          group = Stream,
#          color = Stream
#        )) +
#   geom_line() +
#   geom_point() +
#   scale_color_manual(values = color_sunas) +  # Use the  color suna scale
#   scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")"),
#                      limits = c(0, 0.8)) +
#   scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y"))  +
#   theme_minimal() +
#   labs(title = "Winter SUNA data W/O 1291",
#        #x = "Time",
#        x = NULL, # Remove x-axis label
#     y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# winter_rm_1291
# 
# 
# # Combine suna seasonal plots when 1291 has been removed
# rm_1291_plot <- summer_rm_1291 / fall_rm_1291 / winter_rm_1291
# 
# 
# # Display the combined removed 1291 suna seasonal plots
# windows(width = 16, height = 14)
# rm_1291_plot


###################################### plot suna data with grab samples ########
#create a date range 
start_2024 <- as.Date("2024-06-16")
end_2024 <- as.Date("2024-12-30")
end_2025 <- as.Date("2025-12-30")
aug_sept_start <- as.Date("2024-08-20")
aug_sept_end <- as.Date("2024-09-30")
nov_start <- as.Date("2024-11-05")
nov_end <- as.Date("2024-12-06")
sept_start <- as.Date("2024-09-01")
sept_end <- as.Date("2024-09-30")
######################## filter data down to date ranges ####################

#filter suna and water data to sites locations or dates
# sunas
suna_all_sunas <- suna %>%
  filter(Stream %in% c("South Fork Mouth", "West Fork Below Golf", "North Fork Mouth", "Middle Fork Mouth"))
suna_south_golf <- suna %>%
  filter(Stream %in% c("South Fork Mouth", "West Fork Below Golf"))
suna_south_golf_2024 <- suna_south_golf %>%
  filter(date >= start_2024 & date <= end_2024)
suna_south_golf_aug_sept <- suna_south_golf %>%
  filter(date >= aug_sept_start & date <= aug_sept_end)
 suna_south_golf_sept <- suna_south_golf %>%
   filter(date >= sept_start & date <= sept_end)


  #water
  #in order to run water data go to dissolved_processing.R script and run until plotting commands start
water_all_sunas <- water %>%
  filter(Stream %in% c("South Fork Mouth", "West Fork Below Golf", "North Fork Mouth", "Middle Fork Mouth"))
water_south_golf <- water %>%
  filter(Stream %in% c("South Fork Mouth", "West Fork Below Golf"))
water_south_golf_2024 <- water_south_golf %>%
  filter(Date >= start_2024 & Date <= end_2024)
water_south_golf_aug_sept <- water_south_golf %>%
  filter(Date >= aug_sept_start & Date <= aug_sept_end)
 water_south_golf_sept <- water_south_golf %>%
   filter(Date >= sept_start & Date <= sept_end)


#################### Plot suna analysis with nutrient grab samples and discharge data ########################################

#2024 september data
no3_all_sunas <- ggplot() +
  geom_line(data = suna_all_sunas,
            aes(
              x = time_MST,
              y = nitrate_proc_mgL,
              group = Stream,
              color = Stream
            )) +
  geom_point(data = suna_all_sunas,
             aes(
               x = time_MST,
               y = nitrate_proc_mgL,
               group = Stream,
               color = Stream
             )) +
  scale_color_manual(values = color_sunas) +  # Use the color suna scale
  new_scale_color() +  # Add a new color scale
  geom_point(
    data = water_all_sunas,
    aes(
      x = DateTime,
      y = `Nitrate (mg/L)`,
      group = Stream,
      color = "Stream grab samples"
    ),
    size = 3,
    shape = 17
  ) +
  scale_color_manual(values = c("Stream grab samples" = "black", "Gallatin River above Deer Creek" = "blue"), name = "") +
  scale_y_continuous(
    name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")"),
    limits = c(0, 1),
    sec.axis = sec_axis(~ . * (max(suna$X_00060_00003) - min(suna$X_00060_00003)) + min(suna$X_00060_00003), 
                        name = "Discharge (cfs)", 
                        breaks = seq(3000, 0, by = -200))
    # sec.axis = sec_axis(~ . * (max(combined_data$X_00060_00003) - min(combined_data$X_00060_00003)) + min(combined_data$X_00060_00003), 
    #                     name = "Discharge (cfs)", 
    #                     breaks = seq(1000, 0, by = -200))
  ) +
  geom_line(data = suna_all_sunas,
            aes(
              x = time_MST,
              y = scaled_discharge,
              group = 1,
              color = "Gallatin River above Deer Creek"
            ),
            linetype = "dashed") +
  scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%d %b %Y")) +
  theme_minimal() +
  labs(
    title = "SUNA data: Nitrate Levels and Discharge for September 2024",
    x = NULL,
    y = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")")
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

windows(width = 8, height = 6)
no3_all_sunas


#2024 september data
no3_suna_south_golf_sept <- ggplot() +
  geom_line(data = suna_south_golf_sept,
            aes(
              x = time_MST,
              y = nitrate_proc_mgL,
              group = Stream,
              color = Stream
            )) +
  geom_point(data = suna_south_golf_sept,
             aes(
               x = time_MST,
               y = nitrate_proc_mgL,
               group = Stream,
               color = Stream
             )) +
  scale_color_manual(values = color_sunas) +  # Use the color suna scale
  new_scale_color() +  # Add a new color scale
  geom_point(
    data = water_south_golf_sept,
    aes(
      x = DateTime,
      y = `Nitrate (mg/L)`,
      group = Stream,
      color = "Stream grab samples"
    ),
    size = 3,
    shape = 17
  ) +
  scale_color_manual(values = c("Stream grab samples" = "black", "Gallatin River above Deer Creek" = "blue"), name = "") +
  scale_y_continuous(
    name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")"),
    limits = c(0, 1),
    sec.axis = sec_axis(~ . * (max(suna$X_00060_00003) - min(suna$X_00060_00003)) + min(suna$X_00060_00003),
                        name = "Discharge (cfs)",
                        breaks = seq(600, 0, by = -100))
  ) +
  geom_line(data = suna_south_golf_sept,
            aes(
              x = time_MST,
              y = scaled_discharge,
              group = 1,
              color = "Gallatin River above Deer Creek"
            ),
            linetype = "dashed") +
  scale_x_datetime(breaks = date_breaks("2 days"), labels = date_format("%d %b %Y")) +
  theme_minimal() +
  labs(
    title = "SUNA data: Nitrate Levels and Discharge for September 2024",
    x = NULL,
    y = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")")
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

windows(width = 8, height = 6)
no3_suna_south_golf_sept

# windows(width = 8, height = 6)
#   #full year plot
# plot_suna_south_golf <-ggplot(data = suna_south_golf,
#                          aes(
#                            x = time_MST,
#                            y = nitrate_proc_mgL,
#                            group = Stream,
#                            color = Stream
#                          ))+
#   
#   geom_line( ) +
#   geom_point() +
# geom_hline(aes(yintercept = 0.3, color = "Not to be exceeded"), linetype = "dashed", show.legend = TRUE) +
#   scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   scale_x_datetime(breaks = date_breaks("1 month"), labels = date_format("%b %Y")) +
#   theme_minimal() +
#   labs(title = "SUNA data: Nitrate Levles over time",
#        #x = "Time",
#        x = NULL,
#        y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# plot_suna_south_golf

# 
# #2024 august - September data
# no3_suna_south_golf_aug_sept <- ggplot() +
#   geom_line(data = suna_south_golf_aug_sept,
#             aes(
#               x = time_MST,
#               y = nitrate_proc_mgL,
#               group = Stream,
#               color = Stream
#             )) +
#   geom_point(data = suna_south_golf_aug_sept,
#              aes(
#                x = time_MST,
#                y = nitrate_proc_mgL,
#                group = Stream,
#                color = Stream
#              )) +
#   scale_color_manual(values = color_sunas) +  # Use the color suna scale
#   new_scale_color() +  # Add a new color scale
#   geom_point(
#     data = water_south_golf_aug_sept,
#     aes(
#       x = DateTime,
#       y = `Nitrate (mg/L)`,
#       group = Stream,
#       color = "Stream grab samples"
#     ),
#     size = 3,
#     shape = 17
#   ) +
#   scale_color_manual(values = c("Stream grab samples" = "black", "Gallatin at Gateway Discharge" = "blue"), name = "") +
#   scale_y_continuous(
#     name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")"),
#     limits = c(0, 1),
#     sec.axis = sec_axis(~ . * (max(combined_data$X_00060_00003) - min(combined_data$X_00060_00003)) + min(combined_data$X_00060_00003), 
#                         name = "Discharge (cfs)", 
#                         breaks = seq(1000, 0, by = -200))
#   ) +
#   geom_line(data = suna_south_golf_aug_sept,
#             aes(
#               x = time_MST,
#               y = scaled_discharge,
#               group = 1,
#               color = "Gallatin at Gateway Discharge"
#             ),
#             linetype = "dashed") +
#   scale_x_datetime(breaks = date_breaks("14 days"), labels = date_format("%d %b %Y")) +
#   theme_minimal() +
#   labs(
#     title = "SUNA data: Nitrate Levels and Discharge for 2024",
#     x = "Time",
#     y = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")")
#   ) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# no3_suna_south_golf_aug_sept
# 
#  #2024
# no3_suna_south_golf_2024 <- ggplot() +
#   geom_line(data = suna_south_golf_2024,
#             aes(
#               x = time_MST,
#               y = nitrate_proc_mgL,
#               group = Stream,
#               color = Stream
#             )) +
#   geom_point(data = suna_south_golf_2024,
#              aes(
#                x = time_MST,
#                y = nitrate_proc_mgL,
#                group = Stream,
#                color = Stream
#              )) +
#   scale_color_manual(values = color_sunas) +  # Use the color suna scale
#   new_scale_color() +  # Add a new color scale
#   geom_point(
#     data = water_south_golf_2024,
#     aes(
#       x = DateTime,
#       y = `Nitrate (mg/L)`,
#       group = Stream,
#       color = "Stream grab samples"
#     ),
#     size = 3,
#     shape = 17
#   ) +
#   scale_color_manual(values = c("Stream grab samples" = "black", "Gallatin at Gateway Discharge" = "blue"), name = "") +
#   scale_y_continuous(
#     name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")"),
#     limits = c(0, 1),
#     sec.axis = sec_axis(~ . * (max(combined_data$X_00060_00003) - min(combined_data$X_00060_00003)) + min(combined_data$X_00060_00003), 
#                         name = "Discharge (cfs)", 
#                         breaks = seq(1000, 0, by = -200))
#   ) +
#   geom_line(data = suna_south_golf_2024,
#             aes(
#               x = time_MST,
#               y = scaled_discharge,
#               group = 1,
#               color = "Gallatin at Gateway Discharge"
#             ),
#             linetype = "dashed") +
#   scale_x_datetime(breaks = date_breaks("14 days"), labels = date_format("%d %b %Y")) +
#   theme_minimal() +
#   labs(
#     title = "SUNA data: Nitrate Levels and Discharge for 2024",
#     x = "Time",
#     y = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^ {-1} * ")")
#   ) +
#   theme(axis.text.x = element_text(angle = 45, hjust = 1))
# 
# no3_suna_south_golf_2024


#################### create a suna vs seal no3 data#############################
#create plot of suna and water grabs sample plotted against each other.

# Convert DateTime columns to POSIXct
site_visits <- site_visits %>%
  mutate(DateTime = as.POSIXct(DateTime, format = "%Y-%m-%d %H:%M:%S"))

suna <- suna %>%
  mutate(time_MST = as.POSIXct(time_MST, format = "%Y-%m-%d %H:%M:%S"))

# Function to find the closest two suna readings for a given site visit
find_closest_readings <- function(site_row, suna_df) {
  suna_filtered <- suna_df %>%
    filter(Stream == site_row$Stream)
  
  if (nrow(suna_filtered) == 0) {
    return(tibble())  # Return an empty tibble if no matches are found
  }
  
  suna_filtered <- suna_filtered %>%
    mutate(time_diff = abs(difftime(time_MST, site_row$DateTime, units = "mins"))) %>%
    arrange(time_diff) 
  # %>%
  #   slice(1:2) #controls what slice of the data frame to keep
  
  return(suna_filtered)
}

# Apply the function to each row in site_visits
closest_readings <- site_visits %>%
  rowwise() %>%
  do(find_closest_readings(., suna)) %>%
  ungroup()

#filter the closest readings (suna) df to only have include samples that are with 150 minutes
#of a site visit which we can read in the time dif col
closest_readings <- closest_readings %>%
  filter(time_diff <= 150)

# Aggregate the water data by using means to ensure one-to-many relationship
water_aggregated <- water %>%
  group_by(Date, Stream) %>%
  summarize(Nitrate_mgL = mean(`Nitrate (mg/L)`, na.rm = TRUE))

#Join the water$`Nitrate (mg/L)` by the Date and Stream cols from suna_closest_readings df
# Create a new column in suna_closest_readings with the corresponding Nitrate (mg/L) value
suna_closest_readings <- closest_readings %>%
  left_join(water_aggregated, by = c("date" = "Date", "Stream" = "Stream"))

# Calculate the percentage difference
suna_closest <- suna_closest_readings %>%
  mutate(percent_difference = (nitrate_proc_mgL - Nitrate_mgL) / Nitrate_mgL * 100)


#update data col used in suna closest reading data frame
suna_closest <- suna_closest %>%
  select(Stream, date, time_MST, nitrate_proc_mgL, Nitrate_mgL, percent_difference)

#filter the suna closest readings df by sites
suna_closest_south_golf <- suna_closest %>%
  filter(Stream %in% c("South Fork Mouth", "West Fork Below Golf"))

#filter the suna closest readings df by date
  #year 2024
suna_south_golf_2024 <- suna_closest_south_golf %>%
  filter(date >= start_2024 & date <= end_2024)
  #November 
suna_south_golf_nov <- suna_closest_south_golf %>%
  filter(date >= nov_start & date <= nov_end)
  #august
suna_closest_south_golf_aug <- suna_closest_south_golf %>%
  filter(date >= aug_sept_start & date <= aug_sept_end)

# remove outlier from row 38 of df
suna_closest_south_golf_aug_no_Outlier <- suna_closest_south_golf_aug %>%
  slice(-38)
# remove outlier from row 62 of df
suna_south_golf_2024_no_Outlier <- suna_south_golf_2024 %>%
  slice(-62)

# Export the data to a CSV file
write.csv(suna_closest_south_golf_aug,
          file = "./04_product/For DEQ/Evalute_Suna_nitrate_data_aug.csv", row.names = FALSE)

#plot suna data agains lab analized grab samples
#Plot the % diff between suna NO3 and garb sample NO3

#crate scatter plot
no3_against_suna_aug_spet <- ggplot(data = suna_closest_south_golf_aug_no_Outlier, aes(x = Nitrate_mgL, y = nitrate_proc_mgL, color = Stream)) +
  geom_point(size = 4) +  # Add points to the plot
  geom_smooth(
    method = "lm",
    se = FALSE,
    formula = y ~ x,
    aes(group = Stream),
    show.legend = TRUE
  ) +  # Add the linear line of best fit for each stream
  stat_poly_eq(
    aes(
      label = paste(..eq.label.., ..rr.label.., sep = "~~~"),
      group = Stream
    ),
    formula = y ~ x,
    parse = TRUE,
    label.x = "right",
    label.y = "bottom"
  ) +  # Add the equation and R-squared value
  scale_color_manual(values = color_sunas) +
  scale_y_continuous(name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^
                                     {
                                       -1
                                     } * ")")) +
  theme_minimal() +
  labs(
    title = "SUNA data plotted against Lab Data after removing outlier",
    x = bquote("Grab Sample [" * NO[3] * "]" ~ "(" * mg * ~ L ^ {
      -1
    } * ")"),
    y = bquote("SUNA [" * NO[3] * "]" ~ "(" * mg * ~ L ^ {
      -1
    } * ")")
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
no3_against_suna_aug_spet




  #2024 scatter 
no3_against_suna_2024 <- ggplot(data = suna_south_golf_2024_no_Outlier,
                                aes(x = Nitrate_mgL, y = nitrate_proc_mgL, color = Stream)) +
  geom_point(size = 4) +  # Add points to the plot
  geom_smooth(
    method = "lm",
    se = FALSE,
    formula = y ~ x,
    aes(group = Stream),
    show.legend = TRUE
  ) +  # Add the linear line of best fit for each stream
  stat_poly_eq(
    aes(
      label = paste(..eq.label.., ..rr.label.., sep = "~~~"),
      group = Stream
    ),
    formula = y ~ x,
    parse = TRUE,
    label.x = "right",
    label.y = "bottom"
  ) +  # Add the equation and R-squared value
  scale_color_manual(values = color_sunas) +
  scale_y_continuous(name = bquote("[" * NO[3] * "]" ~ "(" * mg * ~ L ^
                                     {
                                       -1
                                     } * ")")) +
  theme_minimal() +
  labs(
    title = "SUNA data plotted against Lab Data without outliers",
    x = bquote("Grab Sample [" * NO[3] * "]" ~ "(" * mg * ~ L ^ {
      -1
    } * ")"),
    y = bquote("SUNA [" * NO[3] * "]" ~ "(" * mg * ~ L ^ {
      -1
    } * ")")
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
no3_against_suna_2024





# Create the box plot
suna_diff_south_golf <- ggplot(suna_south_golf_2024_no_Outlier,
                                   aes(x = as.factor(date), y = percent_difference, fill = Stream)) +
  geom_boxplot() +
  scale_fill_manual(values = color_sunas) +  
  labs(title = "Percentage Difference Between SUNA processed nitrate
              and Lab Nitrate Across Aug and Sept after removing outliers",
       x = "Date",
       y = "Percentage Difference (%)",
       fill = "Stream") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
suna_diff_south_golf




######################################Create Boxplot##########################################
# Load the tidyverse package
library(tidyverse)

# Convert the date column to POSIXct in the data data frame
grouped_data <- suna
grouped_data$date <- as.POSIXct(grouped_data$date, format = "%Y-%m-%d", tz = "UTC")

# Group the data by suna_idx and date
grouped_data <- grouped_data %>%
  group_by(stream, date)

# Now you can plot your data
windows(width = 8, height = 6)
# Now you can plot your data
ggplot(grouped_data,
       aes(
         x = date,
         y = nitrate_proc_mgL,
         fill = stream
       )) +
  geom_boxplot() +
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  scale_x_datetime(breaks = date_breaks("2 days"), labels = date_format("%Y-%m-%d")) +
  theme_minimal() +
  labs(x = "Time", y = bquote("["*NO[3]-N*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

