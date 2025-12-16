library(AER)
library(ggplot2)
library(glmnet)
library(dplyr)
library(tidyr)
library(ggrepel)
setwd("~/Desktop/EconDev/Final_Paper")

# mapping state competitiveness on turnout rates:

pres_2020 <- data.frame(
  state = c(
    "Alabama","Alaska","Arizona","Arkansas","California","Colorado","Connecticut",
    "Delaware", "Florida","Georgia","Hawaii","Idaho","Illinois","Indiana","Iowa",
    "Kansas","Kentucky", "Louisiana","Maine","Maryland","Massachusetts","Michigan",
    "Minnesota","Mississippi", "Missouri","Montana","Nebraska","Nevada","New Hampshire",
    "New Jersey","New Mexico", "New York","North Carolina","North Dakota","Ohio",
    "Oklahoma","Oregon","Pennsylvania", "Rhode Island","South Carolina","South Dakota",
    "Tennessee","Texas","Utah","Vermont", "Virginia","Washington","West Virginia",
    "Wisconsin","Wyoming"),
  
  state_abb = c(
    "AL","AK","AZ","AR","CA","CO","CT","DE","FL","GA","HI","ID","IL","IN","IA",
    "KS","KY","LA","ME","MD","MA","MI","MN","MS","MO","MT","NE","NV","NH","NJ",
    "NM","NY","NC","ND","OH","OK","OR","PA","RI","SC","SD","TN","TX","UT","VT",
    "VA","WA","WV","WI","WY"
  ),
  
  turnout_percent = c(
    61.46, 68.23, 66.63, 56.17, 68.83, 76.69, 70.09, 68.34, 70.79, 67.06, 55.35, 
    64.94, 66.52, 61.06, 72.04, 65.10, 64.41, 64.14, 74.87, 69.45, 71.31, 73.27, 
    79.21, 60.63, 65.49, 71.34, 69.06, 64.25, 73.96, 72.04, 60.49, 61.71, 71.00, 
    63.07, 67.08, 54.43, 75.33, 69.93, 63.09, 64.71, 65.62, 59.24, 59.79, 67.22, 
    71.25, 71.79, 75.33, 57.19, 75.04, 64.74),
  
  ## these data are grouped together for cross-election analysis
  ## turnout_percent differ in methodology
  
  turnout_1996 <- c(
    NA, 60.66, 46.46, NA, 55.02, NA, 60.35, 52.46, 53.25, 45.82, 45.15,
    61.57, 53.76, 51.04, 59.64, 57.80, 49.30, 58.42, NA, 50.82, 59.32, 56.23,
    66.61, NA, NA, 64.71, 57.80, 41.23, 60.05, 56.91, 49.44, 52.91, NA, 57.12,
    56.64, 51.42, 60.58, NA, NA, 44.08, 62.18, NA, NA, 52.07, 59.99, 51.27,
    59.88, 47.11, NA, 62.53),
  
  pct_born_bred = c(
    66.23,42.88,39.12,60.20,56.27,41.11,53.29,
    42.10,35.05,52.99,53.07,43.38,66.35,66.92,69.46,
    59.28,68.13,77.13,58.90,46.92,58.24,75.84,
    67.47,70.15,64.93,51.14,63.87,27.22,
    40.36,50.42,51.38,62.06,52.87,
    61.02,74.34,59.59,45.20,70.08,53.64,
    51.76,62.30,56.83,57.68,60.72,46.52,
    48.63,46.14,67.21,70.06,41.86
  ),
  
  wait_time_2020 = c(
    19.7, 11.3, 4.5, 9.0, 4.1, 0.8, 8.8, 32.5, 14.3, 23.2, 0.1, 6.1, 9.2, 42.1, 
    6.9, 6.4, 5.1, 15.6, 5.7, 16.4, 3.5, 9.4, 11.0, 16.9, 19.7, 1.3, 5.4, 15.4,
    9.6, 1.6, 22.4, 16.8, 15.3, 7.5, 14.1, 32.3, 0.8, 16.6, 8.3, 34.1, 5.2, 19.0,
    13.7, 3.5, 2.3, 13.3, 0.5, 11.7, 6.8, 7.8),
  
  absolute_margin_1996 <- c(
    6.96, 17.53, 2.23, 16.94, 12.89, 1.37, 18.14, 15.22, 5.70, 1.17, 25.29, 18.53, 
    17.51, 5.58, 10.34, 18.21, 2.25, 20.86, 15.98, 33.39, 13.21, 16.14, 5.13, 6.30, 
    2.88, 18.70, 11.70, 14.50, 30.10, 1.61, 9.95, 17.86, 7.32, 28.86, 4.69, 6.81, 
    6.36, 7.81, 8.09, 9.20, 32.89, 5.83, 3.46, 2.41, 4.93, 21.07, 22.26, 1.95, 12.54, 
    10.33),
  
  absolute_margin_2020 = c(
    25.46, 10.06, 0.31, 27.62, 29.16, 13.5, 20.07, 18.97, 3.36, 0.23, 29.46, 30.77, 
    16.99, 16.07, 8.2, 14.64, 25.94, 18.61, 9.07, 33.21, 33.46, 2.78, 7.11, 16.55, 
    15.39, 16.37, 19.06, 2.39, 7.35, 15.93, 10.79, 23.13, 1.35, 33.34, 8.03, 33.09, 
    16.09, 1.16, 20.78, 11.68, 26.16, 23.21, 5.58, 20.48, 35.41, 10.11, 19.20, 38.93, 
    0.63, 43.38),
  
  pct_college = c(
    27.43, 32.79, 32.43, 25.27, 36.19, 44.42, 42.13, 35.62, 33.16, 34.63, 35.30,
    30.72, 37.14, 28.88, 30.54, 35.40, 26.98, 26.45, 35.99, 48.55, 50.62, 31.67, 
    38.90, 24.78, 31.72, 34.80, 34.45, 27.57, 40.98, 43.10, 30.05, 40.90, 34.91, 
    31.74, 30.72, 27.92, 36.33, 36.54, 36.50, 31.53, 31.67, 30.48, 33.12, 36.81, 
    44.44, 41.81, 40.97, 24.12, 32.54, 29.24),
  
  pct_college_1996 <- c(
    10.1, 15.0, 13.3, 8.9, 15.3, 18.0, 16.2, 13.7, 12.0, 12.9, 15.8, 12.4, 13.6, 
    9.2, 11.7, 14.1, 8.1, 10.5, 12.7, 15.6, 16.6, 10.9, 15.6, 9.7, 11.7, 14.1, 13.1, 
    10.1, 16.4, 16.0, 12.1, 13.2, 12.0, 13.5, 11.1, 11.8, 13.6, 11.3, 13.5, 11.2, 
    12.3, 10.5, 13.9, 15.4, 15.4, 15.4, 15.9, 7.5, 12.1, 13.1), 
  
  informal_helping = c(
    47.7, 55.7, 48.3, 50.6, 47.2, 62.8, 50.2, 63.1, 47.5, 44.2, 45.1, 58.4, 54.7, 
    53.9, 59.2, 57.2, 51.7, 52, 61.5, 53.4, 55.2, 56.8, 62.2, 48.5, 55.3, 67.3, 
    60.9, 42.5, 56.2, 49.9, 46.4, 46.5, 50, 57.3, 56.9, 50.6, 60.2, 60.1, 55.2, 
    57.3, 60.6, 51.6, 48.1, 67, 61.8, 51.1, 57.6, 59.3, 60.4, 56.3),
  
  ## Variables not included in analysis
  
  
  covi_index = c(
    0.78, -0.83, 0.45, 0.80, -1.02, -0.68, 0.03, 0.09, 0.36, 0.09,
    -0.72, 0.53, -1.36, 1.18, -0.15, 0.91, 0.53, 0.11, -0.15, -0.98,
    -1.03, -0.07, 0.37, 1.21, 0.44, 0.66, 0.16, -0.52, 1.44, -0.92,
    0.42, -0.75, -0.49, -0.65, 0.88, 0.60, -2.92, 0.42, -0.59, 0.98,
    0.82, 1.03, 0.93, -1.03, 0.04, -0.16, -2.51, -0.31, 0.77, 0.83
  ),
  
  pop_weighted_density = c(
    462, 805, 1570, 493, 3071, 1578, 1377, 1098, 1489, 783, 2661, 961, 2509, 812, 
    798, 879, 685, 848, 437, 1725, 2433, 1003, 1108, 370, 868, 617, 1092, 2231, 626,
    3042, 972, 9190, 619, 834, 1018, 770, 1519, 1833, 2011, 538, 686, 632, 1391, 
    1555, 447, 1289, 1599, 400, 1058, 624),
  
  median_age = c(
    39.5, 35.3, 38.5, 38.6, 37.3, 37.3, 41.2, 41.4, 42.7, 37.3, 40.0, 40.0, 40.1, 
    38.0, 38.6, 37.3, 39.2, 37.8, 45.0, 39.4, 39.7, 40.1, 38.5, 38.3, 39.1, 40.2, 
    36.9, 38.5, 43.1, 40.2, 38.6, 39.4, 39.2, 35.4, 39.6, 37.1, 39.9, 40.9, 40.3, 
    39.5, 37.6, 39.1, 35.2, 31.5, 43.0, 39.2, 37.9, 43.0, 40.0, 38.7),
  
  pct_over65 = c(
    17.8, 13.1, 18.5, 17.7, 15.2, 15.1, 18.2, 20.0, 21.3, 14.7, 19.6, 16.7, 16.6, 
    16.5, 16.8, 16.8, 17.2, 16.4, 21.8, 16.3, 17.4, 18.2, 16.8, 16.9, 17.7, 19.7, 
    16.5, 16.5, 19.3, 17.0, 18.5, 17.4, 17.1, 16.1, 17.9, 16.4, 18.6, 19.1, 18.2, 
    18.7, 17.6, 17.1, 13.2, 11.7, 20.6, 16.3, 16.2, 20.9, 18.0, 16.5),
  
  charitable_giving = c(
    45.6, 50.4, 49.1, 50.5, 43, 59.5, 56.9, 53.7, 40.2, 46.1, 50.6, 55.6, 54.5, 
    51.6, 53.8, 58.4, 47.1, 45, 53.4, 55.5, 54.9, 49.4, 61, 41.5, 53.1, 56.3, 59.5, 
    39.6, 60.8, 54.6, 42.1, 46.4, 49.7, 57.9, 53.6, 49.1, 59, 56.5, 56.4, 51.3, 
    57.3, 53.2, 46, 62.4, 53.7, 54.6, 55.7, 44.5, 55.9, 49.4),
  
  talking_w_neighbors = c(
    70.6, 69.4, 65.8, 67.9, 66.3, 76.8, 74.4, 76.8, 68.5, 63.1, 67.5, 71.8, 75.1, 
    72.4, 75.3, 72.5, 71.9, 69.7, 76, 73.8, 74.4, 72.9, 80.7, 70.5, 75, 80.6, 77, 
    63.6, 71.2, 71, 63.9, 70, 69.6, 75.6, 73.4, 66.6, 78, 77.5, 74.3, 76, 77.2, 
    71.2, 66.6, 80.5, 78.2, 72.8, 75.9, 76.4, 78.2, 74.1),
  
  formal_volunteering = c(
    23.2, 34.3, 27.4, 27.2, 23.2, 33.9, 32.4, 31.1, 20.8, 25.1, 27.3, 33.8, 29.9, 
    32.4, 35, 35.4, 26.1, 24.8, 36.1, 31.7, 29.9, 27.6, 40.3, 23, 32.2, 36.1, 39.5, 
    20.4, 31.4, 24.5, 23.7, 23.8, 28.3, 32, 31.2, 28.7, 36, 31.7, 23.7, 28.2, 38.8, 
    30, 25.9, 47, 35.8, 32.1, 31.8, 26, 32.7, 34.1),
  
  attending_public_meetings = c(
    7.6, 15, 7.3, 8.6, 9.2, 12.3, 11.6, 10.1, 8.1, 10.1, 9.4, 12.2, 11.9, 9.3, 11.7, 
    10.9, 7.1, 6.8, 18.5, 11.1, 13.2, 10.2, 11.9, 8.2, 10.5, 13.8, 11.6, 7.7, 15.8, 
    9.7, 10.1, 9.8, 8.2, 11.3, 8.7, 8.5, 11.8, 9.6, 12.4, 10.1, 13.3, 8.6, 7.7, 
    13.5, 20.9, 9.1, 10.8, 8, 11.2, 15.9),
  
  discussing_issues_w_neighbors = c(
    30.8, 32.9, 24.2, 27.1, 27.3, 35.8, 33.6, 34.3, 28.2, 28.7, 29.6, 31.8, 31.8, 
    28.9, 32.4, 28.9, 30.9, 30.6, 37, 34.5, 32.4, 29.1, 39, 35.5, 31.2, 38.1, 33.4, 
    25.8, 32.3, 30.7, 26.1, 32.3, 29.7, 33.7, 28.1, 23.2, 34, 31.9, 31.4, 33.7, 
    31.1, 29.5, 26.3, 39.7, 38.8, 31.6, 32.1, 31.2, 34.7, 33.2),
  
  discussing_issues_w_fandf  = c(
    67, 73.3, 67.4, 67.7, 66.2, 77.6, 73.4, 70.6, 62.7, 69, 69.5, 70.6, 72.3, 69.2, 
    69.6, 70.5, 66.4, 62.3, 77.3, 76.8, 72.5, 69.2, 76.6, 65.3, 72.4, 77.1, 74.3, 
    71.5, 73.6, 66.6, 65.7, 70.8, 67.2, 70.9, 70.2, 63.9, 76.5, 70.9, 69.7, 69.8, 
    70.1, 65.4, 65.6, 75, 73.7, 71.2, 76, 63.5, 73, 74.4),
  
  member_of_organization = c(
    19.5, 30.6, 23.9, 26.9, 21.2, 29.7, 28.6, 30.4, 19.7, 22, 24.6, 31.2, 29, 31, 
    30.8, 33.9, 22.8, 20.9, 34.3, 30.2, 28.6, 27.7, 34.7, 20, 28.6, 32.5, 35.6, 
    19.7, 31, 23.1, 21.9, 23.9, 26, 32.7, 28.9, 25.2, 36.1, 32.3, 26, 26.7, 34.6, 
    26.1, 20.7, 38.9, 36.6, 28.7, 28.5, 23.2, 31, 32.6)
)
  

density_data <- data.frame(
  
    wait_time2020 = c(
      19.7, 11.3, 4.5, 9.0, 4.1, 0.8, 8.8, 32.5, 14.3, 23.2, 0.1, 6.1, 
      9.2, 42.1, 6.9, 6.4, 5.1, 15.6, 5.7, 16.4,
      3.5, 9.4, 11.0, 16.9, 19.7, 1.3, 5.4, 15.4, 9.6, 1.6,
      22.4, 16.8, 7.5, 14.1, 32.3, 0.8, 16.6, 8.3, 34.1, 5.2,
      19.0, 13.7, 3.5, 2.3, 13.3, 0.5, 11.7, 6.8, 7.8),
    
    pop_den = c(462, 805, 1570, 493, 3071, 1578, 1377, 1098, 1489, 783,
                2661, 961, 2509, 812, 798, 879, 685, 848, 437, 1725,
                2433, 1003, 1108, 370, 868, 617, 1092, 2231, 626, 3042,
                972, 619, 834, 1018, 770, 1519, 1833, 2011, 538, 686,
                632, 1391, 1555, 447, 1289, 1599, 400, 1058, 624)
)

## regression model

#differences in turnout 1996-2020 explained by differences in college-education?
pres_2020$delta_competitiveness <- pres_2020$absolute_margin_2020 - absolute_margin_1996
pres_2020$delta_college <- pres_2020$pct_college - pres_2020$pct_college_1996
model_turnout_change <- lm(turnout_percent ~ turnout_1996 + delta_college + delta_competitiveness, data = pres_2020)
summary(model_turnout_change)

## turnout regression model
model_2020 <- lm(turnout_percent ~ informal_helping + pct_college + covi_index + absolute_margin_2020, data = pres_2020)
summary(model_2020)

high_help <- pres_2020$turnout_percent[pres_2020$informal_helping > quantile(pres_2020$informal_helping, 0.75)]
low_help  <- pres_2020$turnout_percent[pres_2020$informal_helping < quantile(pres_2020$informal_helping, 0.25)]

mean(high_help)
mean(low_help)

ggplot(pres_2020, aes(x = informal_helping, y = turnout_percent)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE, color = "grey") +
  geom_text_repel(aes(label = state_abb), size = 2) +  # adds state abbreviations
  labs(
    title = "State Turnout in 2020 Presidential vs Informal Helping Rate",
    x = "Informal Helping (%)",
    y = "Turnout (%)"
  ) +
  theme_minimal(base_size = 14)
ggsave("model_graph.pdf")


## "transplant rate explain informal helping? 
model_helping <- lm(informal_helping ~ pct_born_bred, data = pres_2020)
summary(model_helping)


## Georgia turnout case study
plot_df <- data.frame(
  turnout_years = c(2012, 2016, 2020, 2024, 2017, 2019, 2021, 2023),
  national_turnout = c(58.57, 60.12, 66.38, 64.07, NA, NA, NA, NA),
  georgia_turnout = c(59.44, 59.85, 67.06, 68.26, NA, NA, NA, NA),
  national_informal_helping = c(NA, NA, NA, NA, 51.4, 51.7, 50.9, 54.3),
  georgia_informal_helping = c(NA, NA, NA, NA, 43.4, 45.1, 40.8, 47.3)
)

turnout_df <- data.frame(
  year = c(2012, 2016, 2020, 2024),
  georgia_turnout = c(59.44, 59.85, 67.06, 68.26)
)

helping_df <- data.frame(
  year = c(2017, 2019, 2021, 2023),
  georgia_informal_helping = c(43.4, 45.1, 40.8, 47.3)
)

turnout_df <- data.frame(
  year = c(2012, 2016, 2020, 2024),
  Georgia = c(59.44, 59.85, 67.06, 68.26),
  National = c(58.57, 60.12, 66.38, 64.07)
) %>%
  pivot_longer(cols = c(Georgia, National), names_to = "group", values_to = "turnout")

# Informal helping data
helping_df <- data.frame(
  year = c(2017, 2023),
  Georgia = c(43.4, 47.3),
  National = c(51.4, 54.3)
) %>%
  pivot_longer(cols = c(Georgia, National), names_to = "group", values_to = "helping")

# Scale factor to overlay lines on bars
scale_factor <- max(turnout_df$turnout) / max(helping_df$helping)

# Plot
ggplot() +
  # Bars for turnout
  geom_col(data = turnout_df, aes(x = year, y = turnout, fill = group),
           position = "dodge", alpha = 0.7) +
  # Lines for informal helping (scaled)
  geom_line(data = helping_df, aes(x = year, y = helping * scale_factor, color = group),
            linewidth = 1.2) +
  geom_point(data = helping_df, aes(x = year, y = helping * scale_factor, color = group),
             size = 3) +
  scale_y_continuous(
    name = "Turnout (%)",
    sec.axis = sec_axis(~./scale_factor, name = "Informal Helping (%)")
  ) +
  scale_x_continuous(
    breaks = c(2012, 2016, 2020, 2024)  # Only show election years
  ) +
  labs(
    x = "Year",
    title = "Turnout and Informal Helping Rates: Georgia vs. National",
    fill = "Turnout",
    color = "Informal Helping"
  ) +
  theme_minimal() +
  scale_fill_manual(values = c("Georgia" = "steelblue", "National" = "skyblue")) +
  scale_color_manual(values = c("Georgia" = "darkred", "National" = "orange"))
ggsave("georgia_graph.pdf")


# Scatterplot of 1996 vs 2020 turnout
ggplot(pres_2020, aes(x = turnout_1996, y = turnout_percent)) +
  geom_point(size = 2) +
  geom_smooth(method = "lm", se = FALSE, color = "grey") +
  geom_text_repel(aes(label = state_abb), size = 2) +  # adds state abbreviations
  labs(
    title = "State Turnout: 1996 vs 2020 Presidential Elections",
    x = "Turnout 1996 (%)",
    y = "Turnout 2020 (%)"
  ) +
  theme_minimal(base_size = 14)

ggsave("turnout_scatter_1996_2020.pdf")
