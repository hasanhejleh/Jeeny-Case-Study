install.packages("tidyverse")
install.packages("skimr")
install.packages("janitor")
install.packages("dplyr")
install.packages("ggplot2")
install.packages("scales")
install.packages("gridExtra")

library(tidyverse)
library(skimr)
library(janitor)
library(dplyr)
library(ggplot2)
library(scales)
library(gridExtra)

# define path that has files.

path <- "C:/Users/ASROCK/OneDrive/Desktop/Jeeny Case Study/Unclean Data/"

# load the two datasets.

demand <- read_csv(paste0(path, "demand_data - Sheet1.csv"))

supply <- read_csv(paste0(path, "supply_data - Sheet1.csv"))


# check the data was imported successfuly.

glimpse(demand)
str(demand)
summary(demand)

glimpse(supply)
str(supply)
summary(supply)


## we notice that the date columns were imported as a character type
## we need to fix this by reformatting the date columns
## we need to also make sure that the numerical columns are in the correct format
## here the demand dataframe numerical columns were defined as double but the numerical data here
## should all be real numbers with no decimals (integers)
## in the case of the supply dataframe numerical columns the data can remain in double format

# Reformat Date Columns & Extract hour & weekday for analysis

demand$Date <- mdy_hms(demand$Date)
supply$Date <- mdy_hms(supply$Date)

demand <- demand %>%
  mutate(
    hour = hour(Date),
    weekday = wday(Date, label = TRUE)
  )

supply <- supply %>%
  mutate(
    hour = hour(Date),
    weekday = wday(Date, label = TRUE)
  )

# Remove duplicates based on date entry errors using date column

demand <- demand %>% distinct(Date, .keep_all = TRUE)
supply <- supply %>% distinct(Date, .keep_all = TRUE)

# Check & Handle NA/Null values if any. (none were found this time)

colSums(is.na(demand))
colSums(is.na(supply))

# Analyze

## define metrics

## unfulfilled rides rate

### create FF & UFF rates + categorize time periods as undersupplied where applicable
### using a threshold value of 0.75 and a safe guard value of >10 requests for noise purposes

demand <- demand %>%
  mutate(
    unfulfilled_rate = `Unfulfilled Requests` / RidesRequests,
    fulfillment_rate = `RidesBoarded-Detailed` / RidesRequests,
    undersupplied = if_else(
      RidesRequests > 10 & fulfillment_rate < 0.7, 
      TRUE, 
      FALSE
    ),
    hour = hour(Date),
    weekday = wday(Date, label = TRUE),
    week = isoweek(Date)
  )
  
demand %>%
  count(undersupplied)

### since the fulfillment rate is very low and most of our rides are
### going unfulfilled it means that we are undersupplied, however
### just to be sure I created another metric to confirm this demand_supply_ratio
### this ratio is between RidesRequests and active drivers.

## demand-supply gap

### Merge demand & supply into one data frame using left join

demand_supply <- demand %>%
  left_join(supply, by = c("Date", "hour", "weekday")) %>%
  mutate(
    # Derived from existing columns
    # for demand_supply_ratio >1 = undersupply what we mean here is that
    # whenever the ratio is >1 for the amount of requests we receive we require more than 1 driver
    # to be assigned to each request which means an undersupply
    
    demand_supply_ratio = RidesRequests / supply$`Active Drivers`,
    
    
  ) %>%
  mutate(
    undersupplied = if_else(
  RidesRequests > 20 &  # Higher minimum requests to filter noise
    (demand_supply_ratio > 1.5 |  # More realistic imbalance threshold
     fulfillment_rate < 0.6),  # Stricter fulfillment threshold
  TRUE, FALSE
))  %>% 
  mutate(
    supply_gap_severity = case_when(
      demand_supply_ratio > 2.0 | fulfillment_rate < 0.5 ~ "Critical",
      demand_supply_ratio > 1.5 | fulfillment_rate < 0.6 ~ "High",
      demand_supply_ratio > 1.2 ~ "Moderate",
      TRUE ~ "Balanced"
    )
  )
  

# Plot demand-supply ratio vs fulfillment rate
ggplot(demand_supply, aes(x = demand_supply_ratio, y = fulfillment_rate)) +
  geom_point(aes(color = undersupplied), alpha = 0.6) +
  geom_vline(xintercept = 1.2, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "red") +
  labs(title = "Undersupplied Hours Detection",
       x = "Demand/Supply Ratio (Requests per Driver)",
       y = "Fulfillment Rate") +
  scale_color_manual(values = c("TRUE" = "red", "FALSE" = "darkgreen"))


# Visualization & more analysis

## 24-hour demand/supply curve for Q1 (question 1 part a)

hourly_avg <- demand_supply %>%
  group_by(hour) %>%
  summarise(
    avg_demand = mean(RidesRequests),
    avg_supply = mean(`Active Drivers`),
    undersupply_rate = mean(undersupplied)
  )

# Calculate y-axis max for dynamic scaling
y_max <- max(hourly_avg$avg_demand) * 1.1  # 10% buffer above max demand

p1 <- ggplot(hourly_avg, aes(x = hour)) +
  # Core lines and ribbon
  geom_line(aes(y = avg_demand, color = "Demand"), linewidth = 1.2) +
  geom_line(aes(y = avg_supply, color = "Supply"), linewidth = 1.2) +
  geom_ribbon(aes(ymin = avg_supply, ymax = avg_demand, 
                  fill = ifelse(avg_demand > avg_supply, "Undersupply", "Oversupply")), 
              alpha = 0.3) +
  
  # Highlight critical periods (2AM-8AM and 6PM-11PM)
  annotate("rect", 
           xmin = 2, xmax = 8, ymin = 0, ymax = y_max,
           alpha = 0.1, fill = "red") +
  annotate("rect", 
           xmin = 18, xmax = 23, ymin = 0, ymax = y_max,
           alpha = 0.1, fill = "blue") +
  
  # Add labels for both critical periods
  annotate("text", 
           x = 5, y = y_max * 0.9,  # Positioned at 2AM-8AM center
           label = "Early Morning Gap (2AM-8AM)", 
           color = "red", size = 4) +
  annotate("text", 
           x = 20.5, y = y_max * 0.9,  # Positioned at 6PM-11PM center
           label = "Evening Rush (6PM-11PM)", 
           color = "blue", size = 4) +
  
  # Scales and themes
  scale_color_manual(values = c("Demand" = "#E41A1C", "Supply" = "#377EB8"),
                     name = "Metric") +
  scale_fill_manual(values = c("Undersupply" = "red", "Oversupply" = "green"),
                    name = "Supply Status") +
  labs(title = "24-Hour Demand vs Supply Patterns",
       subtitle = "Red shaded areas highlight critical undersupply periods",
       y = "Average Volume", 
       x = "Hour of Day") +
  scale_x_continuous(breaks = seq(0, 23, by = 3)) +
  scale_y_continuous(limits = c(0, y_max)) +  # Dynamic y-axis limits
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(p1)

## b. Weekly undersupply heatmap (the brighter the color the lower the undersupply %)

p2 <- demand_supply %>%
  # Convert weekday to ordered factor
  mutate(weekday = factor(weekday, 
                          levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
                          ordered = TRUE)) %>%
  group_by(weekday, hour) %>%
  summarise(undersupply_rate = mean(undersupplied, na.rm = TRUE)) %>%
  ggplot(aes(x = hour, y = weekday, fill = undersupply_rate)) +
  geom_tile(color = "white", linewidth = 0.3, alpha = 0.9) +
  scale_fill_gradientn(
    colors = c("#f7fbff", "#4292c6", "#08306b"),  # Blue gradient
    labels = scales::percent,
    name = "Undersupply %",
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2)
  ) +
  labs(
    title = "Weekly Driver Shortage Patterns",
    subtitle = "Percentage of time when demand exceeded supply",
    x = "Hour of Day", 
    y = ""
  ) +
  scale_x_continuous(breaks = seq(0, 23, by = 3)) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    panel.grid = element_blank(),
    axis.text.y = element_text(margin = margin(r = -10)),
    legend.key.height = unit(1, "cm")
  ) +
  coord_fixed(ratio = 1)  # Square tiles

print(p2)

## c. Seasonality (by week)

p3 <- demand_supply %>%
  group_by(week) %>%
  summarise(
    fulfillment = mean(fulfillment_rate, na.rm = TRUE)
  ) %>%
  ggplot(aes(x = week, y = fulfillment)) +
  geom_line(color = "#E41A1C", linewidth = 1.5) +
  geom_point(size = 3, color = "#E41A1C") +
  geom_hline(yintercept = 0.7, linetype = "dashed", color = "darkred") +
  scale_y_continuous(
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1),
    name = "Fulfillment Rate"
  ) +
  labs(
    title = "Weekly Fulfillment Rate Trends",
    subtitle = "Dashed line shows 70% target fulfillment threshold",
    x = "Week Number",
    caption = "Critical drops observed in Weeks 9-12"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor.y = element_blank()
  )

print(p3)


# 3. Distribution Analysis -----------------------------------------------

dist_plots <- list(
  ggplot(demand_supply, aes(x = RidesRequests)) + 
    geom_histogram(bins = 30, fill = "skyblue") +
    labs(title = "Demand Distribution"),
  
  ggplot(demand_supply, aes(x = `Active Drivers`)) + 
    geom_histogram(bins = 30, fill = "salmon") +
    labs(title = "Supply Distribution"),
  
  ggplot(demand_supply, aes(x = demand_supply_ratio)) + 
    geom_histogram(bins = 30, fill = "purple") +
    geom_vline(xintercept = 1.2, color = "red") +
    labs(title = "Demand-Supply Ratio Distribution"),
  
  ggplot(demand_supply, aes(x = fulfillment_rate)) + 
    geom_histogram(bins = 30, fill = "darkgreen") +
    geom_vline(xintercept = 0.7, color = "red") +
    labs(title = "Fulfillment Rate Distribution")
)

grid.arrange(grobs = dist_plots, ncol = 2)


dist_plots <- list(
  # Demand Distribution
  ggplot(demand_supply, aes(x = RidesRequests)) + 
    geom_histogram(bins = 30, fill = "skyblue", color = "white") +
    labs(title = "Demand Distribution",
         subtitle = "Peak demand exceeds 1000 ride requests"),
  
  # Supply Distribution
  ggplot(demand_supply, aes(x = `Active Drivers`)) + 
    geom_histogram(bins = 30, fill = "salmon", color = "white") +
    labs(title = "Supply Distribution",
         subtitle = "Typical supply ranges 200-400 active drivers"),
  
  # Demand-Supply Ratio Distribution
  ggplot(demand_supply, aes(x = demand_supply_ratio)) + 
    geom_histogram(bins = 30, fill = "purple", color = "white") +
    geom_vline(xintercept = 1.5, color = "red", linetype = "dashed", linewidth = 1) +
    geom_text(aes(x = 1.5, y = Inf, label = "Severe Undersupply Threshold (1.5)"), 
              color = "red", vjust = 1.5, hjust = -0.10 , size = 3) +
    labs(title = "Demand-Supply Ratio Distribution",
         subtitle = "Values >1.5 indicate critical driver shortages",
         caption = "Adjusted from original 1.2 threshold based on operational data"),
  
  # Fulfillment Rate Distribution
  ggplot(demand_supply, aes(x = fulfillment_rate)) + 
    geom_histogram(bins = 30, fill = "darkgreen", color = "white") +
    geom_vline(xintercept = 0.65, color = "red", linetype = "dashed", linewidth = 1) +
    geom_text(aes(x = 0.65, y = Inf, label = "Minimum Acceptable FF (65%)"), 
              color = "red", vjust = 1.5, hjust = 1 , size = 3) +
    labs(title = "Fulfillment Rate Distribution",
         subtitle = "65% threshold reflects realistic operational targets",
         caption = "Original 70% threshold was rarely achieved")
)

grid.arrange(grobs = dist_plots, ncol = 2)


# 4. Additional Operational Metrics --------------------------------------
## Calculate required additional online hours for undersupplied periods

undersupplied_hours <- demand_supply %>%
  # Convert weekday to ordered factor first
  mutate(weekday = factor(weekday, 
                          levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
                          ordered = TRUE)) %>%
  filter(undersupplied) %>%
  mutate(
    additional_hours_needed = `Unfulfilled Requests` / RidesperOnlineHour
  )

# Summary stats with formatted output
undersupplied_summary <- undersupplied_hours %>%
  group_by(weekday, hour) %>%
  summarise(
    additional_hours_needed = round(mean(additional_hours_needed, na.rm = TRUE), 1),
    missed_rides = round(mean(`Unfulfilled Requests`, na.rm = TRUE)),
    .groups = 'drop'
  ) %>%
  arrange(weekday, hour)  # Sort by weekday (Mon-Sun) then hour

print(undersupplied_summary, n = 168)

# PROBLEM 2 SOLUTION: ONLINE HOURS FOR 65% FF RATE

peak_analysis <- demand_supply %>%
  filter(hour %in% c(2:8, 18:23)) %>%  # Focus on critical periods
  group_by(hour) %>%
  summarise(
    avg_demand = mean(RidesRequests, na.rm = TRUE),
    avg_boarded = mean(`RidesBoarded-Detailed`, na.rm = TRUE),
    current_ff = mean(fulfillment_rate, na.rm = TRUE),
    avg_online_hours = mean(OnlineHours, na.rm = TRUE),
    rides_per_hour = avg_boarded / avg_online_hours,
    unfulfilled_rides = mean(RidesRequests - `RidesBoarded-Detailed`, na.rm = TRUE)
  ) %>%
  mutate(
    target_boarded = avg_demand * 0.65,
    additional_rides_needed = pmax(0, target_boarded - avg_boarded),
    additional_hours_needed = additional_rides_needed / rides_per_hour
  )

ggplot(peak_analysis, 
       aes(x = reorder(factor(hour), additional_hours_needed), 
           y = additional_hours_needed)) +
  geom_col(fill = "#4292c6", width = 0.7) +
  geom_text(aes(label = sprintf("%.1f h", additional_hours_needed)),
            hjust = -0.1, color = "black", size = 3.5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Additional Driver-Hours Needed to Reach 65% Fulfillment Rate",
       subtitle = "Peak Hours: 2AM-8AM and 6PM-11PM",
       x = "Hour of Day",
       y = "Additional Online Hours Required",
       caption = "Calculated based on current rides per hour efficiency") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    panel.grid.major.y = element_blank(),
    axis.text.y = element_text(size = 11)
  )



# Problem 3a: Week 15 Projection / Future Prediction

# Step 1: Calculate Week 14 baseline metrics
week14 <- demand_supply %>% 
  filter(week == 14) %>%
  summarise(
    avg_price_checks = mean(TotalPriceChecks),
    avg_requests = mean(RidesRequests),
    avg_boarded = mean(`RidesBoarded-Detailed`),
    avg_online_hours = mean(OnlineHours),
    rides_per_hour = avg_boarded / avg_online_hours
  )

# Step 2: Model Week 15 changes
week15_projected <- week14 %>%
  mutate(
    # Demand-side: 50% more price checks → Assume conversion rate stays constant
    projected_requests = avg_requests * (1 + 0.5),  # Direct 1:1 mapping
    
    # Supply-side: 15% more online hours
    projected_online_hours = avg_online_hours * 1.15,
    
    # Projected boarded rides (capped at requests)
    projected_boarded = pmin(
      projected_requests,  # Cannot exceed requests
      projected_online_hours * rides_per_hour  # Supply limit
    ),
    
    fulfillment_rate = projected_boarded / projected_requests
  )

# Results
cat(sprintf(
  "Week 15 Projection:\n- Price Checks: %.0f → %.0f (+50%%)\n- Boarded Rides: %.0f → %.0f (+%.1f%%)\n- Fulfillment Rate: %.1f%% → %.1f%%",
  week14$avg_price_checks,
  week14$avg_price_checks * 1.5,
  week14$avg_boarded,
  week15_projected$projected_boarded,
  (week15_projected$projected_boarded / week14$avg_boarded - 1) * 100,
  week14$avg_boarded / week14$avg_requests * 100,
  week15_projected$fulfillment_rate * 100
))

# Visualization for week 15

ggplot(week15_projected) +
  geom_segment(aes(x = "Week 14", xend = "Week 15", 
                   y = avg_boarded, yend = projected_boarded),
               arrow = arrow(length = unit(0.2, "cm")), color = "#377EB8") +
  geom_text(aes(x = "Week 15", y = projected_boarded,
                label = paste0("+", round((projected_boarded/week14$avg_boarded-1)*100, 1), "%")),
            vjust = -1) +
  labs(title = "Week 15 Projection: 50% More Price Checks + 15% More Driver Hours",
       y = "Boarded Rides") +
  theme_minimal()



