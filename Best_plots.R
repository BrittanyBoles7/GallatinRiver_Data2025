#plot showing leslies and my data 
leslie_no3 <- ggplot(data = leslie_data,
                     aes(
                       x = date,
                       y = `NO3+NO2_ugN/L`,
                       group = development,
                       color = development
                     )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  geom_hline(yintercept = 300, linetype = "dashed", color = "red") +
  scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")"),
                     limits = c(0,700)) +
  scale_x_date(breaks = date_breaks("30 days"), labels = date_format("%b %Y")) +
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
conti_no3 <- ggplot(data = conti_data,
                    aes(
                      x = date,
                      y = `NO3+NO2_ugN/L`,
                      group = development,
                      color = development
                    )) +
  geom_boxplot() +
  geom_jitter(width = 0.2, height = 0, alpha = 0.5, size = 3) +  # Add jitter with some transparency
  geom_hline(yintercept = 300, linetype = "dashed", color = "red") +
  scale_y_continuous(name = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")"),
                     limits = c(0,700)) +
  scale_x_date(breaks = date_breaks("30 days"), labels = date_format("%b %Y")) +
  scale_color_manual(values = color_development) +
  theme_minimal() +
  labs(title = 
         "West Fork Gallatin Watershed 2024-2025",
       x = "Time", y = bquote("["*NO[3] + NO[2]*"]" ~ "("*mu*g* ~ N ~ L^{-1}*")")) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )

# Combine the no3+no2 plots
no3_time_plot <- leslie_no3 / conti_no3

# Display the combined no3+no2 plot 
windows(width = 16, height = 14)
no3_time_plot


windows(width = 8, height = 6)
# Assuming 'data' is your data.frame with the required data
ggplot(data = all_dissolved,
       aes(
         x = `chloride_mg/L`,
         y = `NO3+NO2_ugN/L`,
         group = development,
         color = development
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
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.x = element_text(size = 14, face = "bold"),
    axis.title.y = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  )