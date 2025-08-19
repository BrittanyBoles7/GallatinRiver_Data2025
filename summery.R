


#crate linear model that attempts to quantify the data
lm_add <- lm(data = table, nitrate_proc_mgL~stream)
summary(lm_add)

# ANOVA
library(car)
Anova(lm_add)

# Post-hoc test (Tukey's HSD)
anova_model <- aov(nitrate_proc_mgL ~ stream, data = table)
#apply anova model to Tukey test
TukeyHSD(anova_model)

# Interpretation of Your Results
# South Fork Mouth vs. Middle Fork Mouth:
#   
#   diff: 0.001788003 (The mean nitrate concentration in South Fork Mouth is slightly higher than in Middle Fork Mouth by 0.001788003 mg/L).
# lwr: -0.003960283 (The lower bound of the confidence interval).
# upr: 0.007536288 (The upper bound of the confidence interval).
# p adj: 0.7461747 (The adjusted p-value is quite high, indicating that the difference is not statistically significant).
# West Fork Below Golf vs. Middle Fork Mouth:
#   
#   diff: 0.233262947 (The mean nitrate concentration in West Fork Below Golf is higher than in Middle Fork Mouth by 0.233262947 mg/L).
# lwr: 0.227079221 (The lower bound of the confidence interval).
# upr: 0.239446673 (The upper bound of the confidence interval).
# p adj: 0.0000000 (The adjusted p-value is extremely low, indicating a statistically significant difference).
# West Fork Below Golf vs. South Fork Mouth:
#   
#   diff: 0.231474944 (The mean nitrate concentration in West Fork Below Golf is higher than in South Fork Mouth by 0.231474944 mg/L).
# lwr: 0.225560196 (The lower bound of the confidence interval).
# upr: 0.237389693 (The upper bound of the confidence interval).
# p adj: 0.0000000 (The adjusted p-value is extremely low, indicating a statistically significant difference).
# Summary
# Significant Differences: There are significant differences in nitrate concentrations between West Fork Below Golf and both Middle Fork Mouth and South Fork Mouth (p adj < 0.05).
# Non-Significant Difference: There is no significant difference between South Fork Mouth and Middle Fork Mouth (p adj > 0.05).
# These results suggest that the nitrate concentrations in West Fork Below Golf are significantly higher compared to the other two streams, while the concentrations in South Fork Mouth and Middle Fork Mouth are not significantly different from each other.



######################test of assumptions for liner model####################################

plot(anova_model)
# When you use the plot() function on an ANOVA model (or any linear model), it typically generates four diagnostic plots. These plots help you assess the validity of the model assumptions and identify any potential issues with the model. Here's what each plot tells you:
# 
# Residuals vs Fitted:
# 
# Purpose: Checks the linearity assumption and helps identify non-linearity, unequal error variances, and outliers.
# Interpretation: The residuals should be randomly scattered around the horizontal line (y = 0) without any clear pattern. A funnel shape indicates heteroscedasticity (non-constant variance).
# Normal Q-Q (Quantile-Quantile) Plot:
# 
# Purpose: Assesses the normality of the residuals.
# Interpretation: The points should lie approximately along the reference line. Deviations from this line suggest departures from normality.
# Scale-Location (or Spread-Location) Plot:
# 
# Purpose: Checks the homoscedasticity (constant variance) assumption.
# Interpretation: The residuals should be spread equally along the range of fitted values. A horizontal line with equally spread points indicates homoscedasticity. A pattern (e.g., a funnel shape) suggests heteroscedasticity.
# Residuals vs Leverage:
# 
# Purpose: Identifies influential observations (outliers) that have a disproportionate impact on the model.
# Interpretation: Points outside the Cook's distance lines (dashed lines) are considered influential. High leverage points with large residuals are particularly influential.























####################################################### Not sure what i was doing below ######################

#### SUNA stats mean, min and max of each SUNA by date

#Summary of SUNA data based on date and SUNA device
NO3_stat <- data %>%
  group_by(suna_idx, date) %>%
  summarise(mean_nitrate_proc_mgL = mean(nitrate_proc_mgL, na.rm = TRUE),
            min_nitrate_proc_mgL = min(nitrate_proc_mgL, na.rm = T),
            max_nitrate_proc_mgL = max(nitrate_proc_mgL, na.rm = T)
  )

# Accessing individual summaries
summary_1290 <- NO3_stat[["SATNPRO1290"]]
summary_1286 <- NO3_stat[["SATNPRO1286"]]

# Convert the date column to POSIXct in the NO3_stat data frame
NO3_stat$date <- as.POSIXct(NO3_stat$date, format = "%Y-%m-%d", tz = "MST")

# Now reshape the data to long format
NO3_stat_long <- NO3_stat %>%
  pivot_longer(
    cols = c(mean_nitrate_proc_mgL, min_nitrate_proc_mgL, max_nitrate_proc_mgL),
    names_to = "stat",
    values_to = "nitrate_proc_mgL"
  )

# Replace the stat column with "mean", "min", "max"
NO3_stat_long$stat <- rep(c("mean", "min", "max"), nrow(NO3_stat))

# Now you can plot your data
ggplot(NO3_stat_long,
       aes(
         x = date,
         y = nitrate_proc_mgL,
         group = suna_idx,
         color = suna_idx
       )) +
  #geom_line() +
  geom_point() +
  scale_y_continuous(name = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  scale_x_datetime(breaks = date_breaks("2 days"), labels = date_format("%Y-%m-%d")) +
  theme_minimal() +
  labs(x = "Time", y = bquote("["*NO[3]*"]" ~ "("*mg* ~ L^{-1}*")")) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


#### STATISTICAL SIGNIFICANCE OF THE DIFFERENCE BETWEEN SUNAs READING IN THE SAME STREAM
NO3means <- data %>%
  group_by(suna_idx, date) %>%
  summarise(
    ave_nitrate_proc_mgL = mean(nitrate_proc_mgL, na.rm = TRUE)
  )

print(NO3means)

languages <- data.frame(Order = 1:28,
                        Language = NO3means$suna_idx,
                        Correctness = NO3means$ave_nitrate_proc_mgL)

# Find means for language A and B
cat("Means for language A and B \n")
(means <- with(languages, tapply(X = Correctness, INDEX = Language, FUN = mean)))
cat("\n")

# Find n for language A and B
cat("n for languages A and B \n")
ns <- with(languages, tapply(X = Correctness, INDEX = Language, FUN = length))
cat("\n")

# Find the difference between language A and language B
cat("difference in means between language A and B: ",(meanDiff <- means[[2]] - means[[1]]),"\n\n")

ybar_a <- means[[1]]
ybar_b <- means[[2]]

n_a <- ns[[1]]
n_b <- ns[[2]]

y_a <- languages$Correctness[languages$Language == "SATNPRO1286"]
y_b <- languages$Correctness[languages$Language == "SATNPRO1290"]

# Table 7.6 t0 calculations
cat("table 7.6 t0 calculations: \n")
cat("Difference in Means = ", ybar_b - ybar_a, "\n")
cat("A variance = ",s2_a <- (sum((y_a - ybar_a)^2))/(n_a - 1),"\n")
cat("B variance = ", s2_b <- (sum((y_b - ybar_b)^2))/(n_b - 1), "\n")
cat("Total variance = ",s2 <- ((n_a - 1)*s2_a + (n_b - 1)*s2_b)/((n_a-1)+(n_b-1)),"\n")
cat("t0 = ",t0 <- (meanDiff - 0)/sqrt(s2*((1/n_a) + (1/n_b))),"\n\n")


### change to your t value after consulting t table. #####

cat(" If we consult the value 0.44 in the t table with 9 degrees of freedom (see Table 
III.3 in Annex III), we find that the value 0.44 is between 0.260 and 0.697. The 
table tells us that the probabilities of a higher value being output are 0.4 for 0.260 
and 0.25 for 0.697. \n
So, greater differences between the means than we have found (1.69) would be 
detected as often as 25% to 40% of the time. Therefore, the null hypothesis cannot 
be rejected, and we can state that the difference found is due to chance and not to 
either of the processes being effectively better and causing fewer errors. \n
The null hypothesis is generally rejected when P(t≥t0)<5%. This probability value 
is also often termed p-value.\n\n")

# This function gives you the exact probability of 0.44 in this t-distribution
cat("Exact probabilitity of value = 0.44: ",pt(0.44, df = 9),"\n")



# Calculate the mean reliability of process A and process B
cat("mean reliability: \n")
(processMeans <- with(NO3means, tapply(X = date, INDEX = suna_idx, FUN = mean)))
cat("\n")

stat_1286 <- processMeans[[1]]
stat_1290 <- processMeans[[2]]
