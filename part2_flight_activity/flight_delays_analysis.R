#############################################################################
# MATH 2018 - Assessment 2, Project Part 2: Flight delays in the USA
# Student: Ayesha Siddiqa

#
# Purpose: Load the flights data, clean it, and run the analyses
#          used in the written report.
#
# How to run:
#   1. Put this script and flights_sample_3m.csv in the same folder.
#   2. In RStudio: Session > Set Working Directory > To Source File Location.
#   3. Run the whole script from top to bottom.
#
# Software: R version 4.6.1, Windows
# Packages: dplyr, tidyr, ggplot2, e1071
# Note: no loops are used, all calculations are vectorised.
#############################################################################

# ---------- 0. Setup ------------

rm(list = ls())

library(dplyr)
library(tidyr)
library(ggplot2)
library(e1071)

# ---------- 1. Load data ------------

# read the full file (3 million rows, 32 columns)
flights_all <- read.csv("flights_sample_3m.csv")

head(flights_all)

# keep only the columns needed for part 2
flights <- flights_all[, c("FL_DATE", "AIRLINE", "ORIGIN", "DEST",
                           "DISTANCE", "AIR_TIME",
                           "DELAY_DUE_CARRIER", "DELAY_DUE_WEATHER",
                           "DELAY_DUE_NAS", "DELAY_DUE_SECURITY",
                           "DELAY_DUE_LATE_AIRCRAFT")]

# remove the large data frame to free memory
rm(flights_all)

# check what was kept
dim(flights)
head(flights)
summary(flights)

# the data has 3,000,000 flights from 18 airlines across 380 airports
# AIR_TIME has 86,198 NAs, these are cancelled or diverted flights that never completed
# the five DELAY_DUE columns each have about 2.47 million NAs
# this is normal as delay reasons are only recorded when a flight was actually delayed

# ---------- 2. Add year column ------------

# FL_DATE is stored as character, convert it to a proper date
flights$FL_DATE <- as.Date(flights$FL_DATE)

# extract the year from each date as a number
flights$YEAR <- as.numeric(format(flights$FL_DATE, "%Y"))

# check how many flights are in each year
table(flights$YEAR)

### Question 1 ----------------------------------------------------------------
# Study the total number of flights completed by all airlines per year,
# by each airline overall, and by each airline per year

# ----- 1a. Total flights per year (all airlines combined) -----

flights_per_year <- flights %>%
  group_by(YEAR) %>%
  summarise(total_flights = n()) %>%
  ungroup()

print(flights_per_year)

# bar chart of total flights per year
ggplot(flights_per_year, aes(x = factor(YEAR), y = total_flights, fill = factor(YEAR))) +
  geom_bar(stat = "identity") + # use actual values not counts
  xlab("Year") +
  ylab("Number of flights") +
  ggtitle("Total number of flights per year") +
  scale_y_continuous(labels = function(x) paste0(round(x / 1000), "k")) + # show full numbers not scientific notation
  theme_bw() +
  theme(legend.position = "none") # no legend needed as x axis already shows year

# 2019 had the most flights with 757,673
# 2023 had the fewest with 463,484 but the data only covers January to August 2023
# 2020 had the second fewest with 479,350 due to COVID-19 travel restrictions
# flights recovered gradually in 2021 and 2022 after the 2020 drop

# ----- 1b. Total flights per airline (all years combined) -----

flights_per_airline <- flights %>%
  group_by(AIRLINE) %>%
  summarise(total_flights = n()) %>% # count flights per airline
  arrange(desc(total_flights)) %>% # sort from most to least
  ungroup()

print(flights_per_airline)

# bar chart of total flights per airline
ggplot(flights_per_airline, aes(x = reorder(AIRLINE, total_flights),
                                y = total_flights,
                                fill = AIRLINE)) +
  geom_bar(stat = "identity") + # use actual values not counts
  coord_flip() + # horizontal bars so airline names fit
  xlab("Airline") +
  ylab("Number of flights") +
  ggtitle("Total number of flights per airline (2019 to 2023)") +
  scale_y_continuous(labels = function(x) paste0(round(x / 1000), "k")) + # show full numbers not scientific notation
  theme_bw() +
  theme(legend.position = "none") # no legend needed as x axis already shows year


# Southwest Airlines had the most flights overall with 576,470
# Delta, American and SkyWest were the next three busiest airlines
# ExpressJet Airlines had the fewest flights with 19,082
# the top 5 airlines together operated more flights than the remaining 13 airlines combined

# ----- 1c. Total flights per airline per year -----

flights_per_airline_year <- flights %>%
  group_by(AIRLINE, YEAR) %>%
  summarise(total_flights = n(), .groups = "drop") %>%  # count flights for each airline-year combination
  ungroup()

print(n = 83, flights_per_airline_year)

# faceted bar chart: one panel per airline, bars show flights per year
ggplot(flights_per_airline_year, aes(x = factor(YEAR), y = total_flights, fill = factor(YEAR))) +
  geom_bar(stat = "identity") +
  facet_wrap(~ AIRLINE, scales = "free_y") + # separate panel per airline, y axis scales independently
  xlab("Year") +
  ylab("Number of flights") +
  ggtitle("Number of flights per airline per year") +
  scale_fill_discrete(name = "Year") + # legend title
  scale_y_continuous(labels = function(x) paste0(round(x / 1000), "k")) + # show numbers as 100k not 1e+05
  theme_bw() +
  theme(legend.position = "bottom", # legend at the bottom
        axis.text.x = element_text(size = 7), # small text so years fit
        strip.text = element_text(size = 7)) # smaller panel titles so long names fit)

# every airline shows a sharp drop in 2020 due to COVID-19 travel restrictions
# most airlines recovered by 2021 and 2022 but did not fully return to 2019 levels
# 2023 appears lower than 2022 for most airlines but the data only covers January to August 2023
# ExpressJet only has data for 2019 and 2020 as the airline stopped operating after 2020
# Horizon Air only appears in 2021 and 2022 in this dataset
# Southwest is the busiest airline in every year it appears in the data



### Question 2 ----------------------------------------------------------------
# Study the number of flights per day for each airport (consider both
# departures and arrivals). Select the three busiest and three least busy
# airports and provide appropriate numerical and graphical summaries.



# ----- 2a. Count departures per airport per day -----
# ORIGIN is the departure airport
# each row in flights is one flight, so n() counts flights
departures_per_day <- flights %>%
  group_by(AIRPORT = ORIGIN, FL_DATE) %>% # rename ORIGIN to AIRPORT for clarity
  summarise(flights_count = n(), .groups = "drop") %>%   # .groups = "drop" removes the warning
  ungroup()

head(departures_per_day)

# departures_per_day shows how many flights departed from each airport each day
# ABE airport had between 1 and 2 departures per day in early 2019



# ----- 2b. Count arrivals per airport per day -----
# DEST is the arrival airport
arrivals_per_day <- flights %>%
  group_by(AIRPORT = DEST, FL_DATE) %>% # rename DEST to AIRPORT so it matches departures table
  summarise(flights_count = n(), .groups = "drop") %>%  # .groups = "drop" removes the warning
  ungroup()

head(arrivals_per_day)

# arrivals_per_day shows how many flights arrived at each airport each day


# ----- 2c. join departures and arrivals and add them together -----
# join by AIRPORT and FL_DATE so each row matches the same airport on the same day
flights_per_day <- left_join(departures_per_day, arrivals_per_day,
                             by = c("AIRPORT", "FL_DATE")) %>%
  rename(departures = flights_count.x,  # .x means it came from the left table (departures)
         arrivals = flights_count.y) %>%  # .y means it came from the right table (arrivals)
  mutate(arrivals = ifelse(is.na(arrivals), 0, arrivals),  # replace NA arrivals with 0
         departures = ifelse(is.na(departures), 0, departures), # replace NA departures with 0
         total_flights = departures + arrivals) %>%  # add them together
  ungroup()

head(flights_per_day)

# flights_per_day combines departures and arrivals for each airport on each day
# ATL on 2 January 2019 had 2 departures and 3 arrivals giving 5 total flights that day



# ----- 2d. find total flights per airport across all days -----
airport_totals <- flights_per_day %>%
  group_by(AIRPORT) %>%
  summarise(grand_total = sum(total_flights), .groups = "drop") %>%
  arrange(desc(grand_total)) %>%
  ungroup()

print(n = 20, airport_totals) # print top 20 to see the range

# print the bottom 10 to see the least busy airports
print(n = 10, tail(airport_totals, 10))

# there are 380 airports in the dataset
# ATL is the busiest with 307,125 total flights and IPT and FLO are the least busy with only 10 flights each


# ----- 2e. select 3 busiest and 3 least busy airports -----
# airport_totals is already sorted from busiest to least busy
busiest_airports <- head(airport_totals, 3)  # first 3 rows = busiest
least_busy_airports <- tail(airport_totals, 3) #last 3 rows = least busy

# combine into one table for filtering
selected_airports <- rbind(busiest_airports, least_busy_airports)
print(selected_airports)

# selected the 3 busiest airports: ATL, DFW and ORD
# selected the 3 least busy airports: ILG, FLO and IPT


# ----- 2f. filter daily data to only the 6 selected airports -----
# %in% checks if AIRPORT value is in the list of selected airport codes
flights_selected <- flights_per_day %>%
  filter(AIRPORT %in% selected_airports$AIRPORT)

# add year column for plotting
flights_selected$YEAR <- as.numeric(format(flights_selected$FL_DATE, "%Y"))

# numerical summary: min, max, mean and median daily flights per airport
numeric_summary <- flights_selected %>%
  group_by(AIRPORT) %>%
  summarise(
    min_daily    = min(total_flights),
    max_daily    = max(total_flights),
    mean_daily   = round(mean(total_flights)),
    median_daily = round(median(total_flights)),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_daily)) %>%
  ungroup()

print(numeric_summary)

# ATL is the busiest airport with an average of 180 flights per day and a maximum of 279
# DFW and ORD are the second and third busiest with averages of 153 and 144 flights per day
# FLO and ILG are the least busy with an average of only 1 flight per day
# IPT averages 2 flights per day with a maximum of only 3



# ----- 2g. plot daily flights for the 3 busiest airports -----
flights_busiest <- flights_selected %>%
  filter(AIRPORT %in% busiest_airports$AIRPORT)  # keep only ATL, DFW, ORD

ggplot(flights_busiest, aes(x = FL_DATE, y = total_flights, colour = factor(YEAR))) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ AIRPORT, scales = "free_y", ncol = 1) + # stack vertically for easy comparison
  xlab("Date") +
  ylab("Number of flights per day") +
  ggtitle("Daily flights for the 3 busiest airports") +
  scale_colour_discrete(name = "Year") +  # legend title
  theme_bw() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(size = 7),
        strip.text = element_text(size = 8),
        legend.key.width = unit(1.5, "cm")) # wider legend keys so colour lines are visible


# all three busiest airports show a sharp drop in early 2020 due to COVID-19 travel restrictions
# ATL dropped from around 200 flights per day to below 100 at the lowest point in 2020
# flights gradually recovered through 2021 and 2022 but did not fully return to 2019 levels by 2023



# ----- 2h. plot daily flights for the 3 least busy airports -----
flights_least <- flights_selected %>%
  filter(AIRPORT %in% least_busy_airports$AIRPORT)  # keep only FLO, ILG, IPT

ggplot(flights_least, aes(x = FL_DATE, y = total_flights, colour = factor(YEAR))) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ AIRPORT, scales = "free_y", ncol = 1) +
  xlab("Date") +
  ylab("Number of flights per day") +
  ggtitle("Daily flights for the 3 least busy airports") +
  scale_colour_discrete(name = "Year") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") + # show only year on x axis
  scale_y_continuous(breaks = function(x) seq(floor(min(x)), ceiling(max(x)), by = 1)) + # whole numbers only on y axis
  theme_bw() +
  theme(legend.position = "bottom",
        axis.text.x = element_text(size = 7),
        strip.text = element_text(size = 8),
        legend.key.width = unit(1.5, "cm")) # wider legend keys so colour lines are visible

# the plot only shows years where each airport had recorded flights
# see section 2i for the exact yearly breakdown

# ----- 2i. total flights per year for the 3 least busy airports -----
least_busy_by_year <- flights_least %>%
  group_by(AIRPORT, YEAR) %>%
  summarise(total = sum(total_flights), .groups = "drop")

print(least_busy_by_year)
# FLO only had flights in 2022 with 10 total
# ILG had 14 flights in 2021 and 4 in 2022
# IPT had 10 flights in 2020 only
# none of the three airports had any flights in 2019 or 2023
# this explains why the least busy airport plot shows no data for most years



### Question 3 ----------------------------------------------------------------
# Study the delay reasons: DELAY_DUE_CARRIER, DELAY_DUE_WEATHER, DELAY_DUE_NAS,
# DELAY_DUE_SECURITY, DELAY_DUE_LATE_AIRCRAFT

# ----- 3a. check the delay columns -----
summary(flights[, c("DELAY_DUE_CARRIER", "DELAY_DUE_WEATHER",
                    "DELAY_DUE_NAS", "DELAY_DUE_SECURITY",
                    "DELAY_DUE_LATE_AIRCRAFT")])

# all five delay columns have 2,466,137 NAs out of 3,000,000 rows
# this means about 533,863 flights had a delay reason recorded, around 18% of all flights
# DELAY_DUE_LATE_AIRCRAFT has the highest average delay at 25.47 minutes
# DELAY_DUE_CARRIER is the second highest at 24.76 minutes
# DELAY_DUE_SECURITY has an average of only 0.15 minutes so security delays are very rare
# the maximum carrier delay was 2,934 minutes which is nearly 2 days

# ----- 3b. reshape delay columns from wide to long format -----
# pivot_longer() converts the 5 separate delay columns into two columns:
# delay_reason: the name of the delay type
# delay_minutes: the number of minutes for that delay
delays_long <- flights %>%
  select(DELAY_DUE_CARRIER, DELAY_DUE_WEATHER, DELAY_DUE_NAS,
         DELAY_DUE_SECURITY, DELAY_DUE_LATE_AIRCRAFT) %>%
  pivot_longer(
    cols = everything(),        # apply to all selected columns
    names_to = "delay_reason",  # column names become values in this new column
    values_to = "delay_minutes" # cell values go into this new column
  ) %>%
  filter(!is.na(delay_minutes) & delay_minutes > 0)   # remove NAs and zero delays

head(delays_long)
dim(delays_long)

# pivot_longer() converted the 5 delay columns into two columns: delay_reason and delay_minutes
# a zero value means that reason did not cause the delay, so zeros are removed with delay_minutes > 0
# after removing NAs and zeros there are 846,629 real delay instances remaining
# one flight can appear more than once if multiple reasons contributed to its delay

# ----- 3c. numerical summary of delay reasons -----
delay_summary <- delays_long %>%
  group_by(delay_reason) %>%
  summarise(
    total_delays   = n(),
    mean_minutes   = round(mean(delay_minutes), 1),
    median_minutes = round(median(delay_minutes), 1),
    q1             = round(quantile(delay_minutes, 0.25), 1),
    q3             = round(quantile(delay_minutes, 0.75), 1),
    iqr            = round(IQR(delay_minutes), 1),
    max_minutes    = max(delay_minutes),
    skewness       = round(skewness(delay_minutes), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(total_delays))

print(delay_summary)


# carrier delays are the most common with 296,951 instances
# late aircraft delays are the second most common with 259,014 instances
# NAS delays are third with 256,477 instances
# weather delays are much less common with 31,428 instances
# security delays are extremely rare with only 2,759 instances
# weather delays have the highest mean at 67.7 minutes and the highest IQR at 59 minutes
# this means weather delays are both the longest and the most variable
# late aircraft delays are the second highest mean at 52.5 minutes with an IQR of 48 minutes
# NAS and security delays are shorter and more consistent with IQRs of 22 and 21 minutes
# all five delay reasons are positively skewed, meaning most delays are short but some are very long
# security delays have the highest skewness at 10.60, followed by NAS at 9.64
# carrier delays have the longest single delay at 2,934 minutes

# ----- 3d. box plot of delay minutes by delay reason -----
ggplot(delays_long, aes(x = delay_reason, y = delay_minutes, fill = delay_reason)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 3000)) +
  xlab("Delay reason") +
  ylab("Delay minutes") +
  ggtitle("Distribution of delay minutes by delay reason (Zoomed out)") +
  scale_x_discrete(labels = c(
    "DELAY_DUE_CARRIER"        = "Carrier",
    "DELAY_DUE_LATE_AIRCRAFT"  = "Late aircraft",
    "DELAY_DUE_NAS"            = "NAS",
    "DELAY_DUE_SECURITY"       = "Security",
    "DELAY_DUE_WEATHER"        = "Weather"
  )) +
  theme_bw() +
  theme(legend.position = "none")

# carrier and late aircraft delays have the most extreme outliers reaching nearly 2934 and 2557 minutes
# NAS delays have outliers up to 1741 minutes and weather up to 1653 minutes
# security delays have the fewest and least extreme outliers with a maximum of 1185 minutes
# all five delay reasons show extreme outliers far above the main distribution
# the boxes are too small to read at this scale but the full outlier range is visible


# ----- 3e. zoomed box plot to show box details more clearly -----
ggplot(delays_long, aes(x = delay_reason, y = delay_minutes, fill = delay_reason)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 200)) +
  xlab("Delay reason") +
  ylab("Delay minutes") +
  ggtitle("Distribution of delay minutes by delay reason (zoomed to 200 minutes)") +
  scale_x_discrete(labels = c(
    "DELAY_DUE_CARRIER"        = "Carrier",
    "DELAY_DUE_LATE_AIRCRAFT"  = "Late aircraft",
    "DELAY_DUE_NAS"            = "NAS",
    "DELAY_DUE_SECURITY"       = "Security",
    "DELAY_DUE_WEATHER"        = "Weather"
  )) +
  theme_bw() +
  theme(legend.position = "none")

# weather delays have the tallest box showing the most spread in delay duration
# weather delays have the highest whisker ending around 160 minutes
# late aircraft delays have the second tallest box with a whisker ending around 140 minutes
# carrier delays have a moderate spread with a median around 20 minutes
# NAS and security delays have the smallest and lowest boxes indicating shorter and more consistent delays
# security shows many individual outlier dots above 100 minutes because there are very few security delays overall

### Question 4 ----------------------------------------------------------------
# Study the relationship between DISTANCE and AIR_TIME.
# Run correlation and linear regression analysis.

# ----- 4a. check DISTANCE and AIR_TIME for missing values -----
summary(flights[, c("DISTANCE", "AIR_TIME")])

# DISTANCE has no missing values
# AIR_TIME has 86,198 missing values, these are likely cancelled or diverted flights
# these rows will be removed before analysis

# ----- 4b. remove rows with missing AIR_TIME -----
flights_clean <- flights %>%
  filter(!is.na(AIR_TIME))

nrow(flights_clean)

# 2,913,802 rows remain after removing flights with missing AIR_TIME
# this is the full dataset available for correlation and regression analysis

# ----- 4c. correlation between DISTANCE and AIR_TIME -----
cor_result <- cor(flights_clean$DISTANCE, flights_clean$AIR_TIME)
print(cor_result)

# Pearson correlation is used because both variables are numeric and the relationship is expected to be linear
# the correlation between DISTANCE and AIR_TIME is 0.984
# this is a very strong positive correlation, close to the maximum possible value of 1
# it means that as the distance of a flight increases, the air time increases almost proportionally
# longer flights almost always take more time in the air as expected

# ----- 4d. linear regression of AIR_TIME on DISTANCE -----
distance_airtime_model <- lm(AIR_TIME ~ DISTANCE, data = flights_clean)
summary(distance_airtime_model)

# the intercept is 17.91 minutes, which is the estimated air time when distance is zero
# it represents fixed time costs like taxiing, takeoff and landing that occur on every flight
# the slope is 0.1164, meaning for every extra mile of distance, air time increases by about 0.116 minutes
# a flight that is 100 miles longer is expected to take roughly 11.6 extra minutes in the air
# the R-squared is 0.968, meaning 96.8% of the variation in air time is explained by distance alone
# the regression equation is: AIR_TIME = 17.91 + 0.1164 x DISTANCE

# ----- 4e. scatter plot of DISTANCE vs AIR_TIME (sample of 10,000 flights) -----
set.seed(123) # ensure the same random sample is picked every time the code is run
flights_sample <- flights_clean[sample(nrow(flights_clean), 10000), ]

ggplot(flights_sample, aes(x = DISTANCE, y = AIR_TIME)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_smooth(method = "lm", colour = "red", se = FALSE) +
  xlab("Distance (miles)") +
  ylab("Air time (minutes)") +
  ggtitle("Relationship between flight distance and air time (sample of 10,000 flights)") +
  theme_bw()

# the scatter plot shows a clear strong positive linear relationship between distance and air time
# the red regression line fits the data well across the full range from short to long flights
# the spread around the line is small relative to the overall trend
# some flights take longer or shorter than expected due to wind conditions and routing


# ----- 4f. predict air time for a specific flight distance -----
predict(object = distance_airtime_model, newdata = data.frame(DISTANCE = 1000))

# the model predicts an air time of 134.35 minutes for a flight distance of 1000 miles
# this can be verified using the regression equation: 17.91 + 0.1164 x 1000 = 134.31 minutes
# the small difference is due to rounding in the displayed coefficients
# 1000 miles falls within the range of the data so this is an interpolation prediction
