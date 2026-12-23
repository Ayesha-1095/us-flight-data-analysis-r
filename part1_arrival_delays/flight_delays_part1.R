#############################################################################
# MATH 2018 - Assessment 2, Project Part 1: Flight delays in the USA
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
# Packages: dplyr, e1071 (used as e1071::skewness)
#
# Note: no loops are used, all calculations are vectorised. Running time is a few minutes.
#############################################################################

# ---------- 0. Setup ------------

# Clean up global environment
rm(list = ls())

# load the package for data manipulation
library(dplyr)

# ----------- 1. Load data -------------

# read the full file (3 million rows, 32 columns), this can take a few minutes
flights.all <- read.csv("flights_sample_3m.csv")

# only 6 of the 32 columns are needed for the analysis, so keeping just those
# FL_DATE (to create YEAR), AIRLINE, ARR_DELAY, DISTANCE,
# CANCELLED and DIVERTED (to check flights that never arrived normally)
flights <- flights.all[, c("FL_DATE", "AIRLINE", "ARR_DELAY", "DISTANCE", "CANCELLED", "DIVERTED")]

# remove the large data frame to free memory
rm(flights.all)

# check what was kept
dim(flights)      
head(flights)     
summary(flights)  

# the data has 3,000,000 flights from 18 airlines over 1,704 different days
# ARR_DELAY has 86,198 missing values
# the mean delay (4.3 min) is above the median (-7 min), so a long tail of very late
# flights pulls the mean up; the maximum delay is 2934 minutes (2934/60 = 48.9 - about 49 hours)

# ----------- 2. Clean data -------------

# ARR_DELAY has missing values, so first check why

# total number of missing arrival delays
sum(is.na(flights$ARR_DELAY))

# percentage of flights with a missing arrival delay
sum(is.na(flights$ARR_DELAY)) / nrow(flights) * 100

# number of flights that were cancelled or diverted
sum(flights$CANCELLED == 1 | flights$DIVERTED == 1)

# missing delays that are NOT cancelled or diverted
sum(is.na(flights$ARR_DELAY) & flights$CANCELLED == 0 & flights$DIVERTED == 0)

# 86,198 flights (2.9%) have no arrival delay
# 86,196 flights were cancelled or diverted, so they never arrived normally
# only 2 missing delays are unexplained, which is negligible
# these flights have no arrival delay to measure, so they are removed

# keep only the rows where ARR_DELAY is not missing
flights.clean <- flights[!is.na(flights$ARR_DELAY), ]

# check the number of rows left (3,000,000 - 86,198 = 2,913,802)
dim(flights.clean)

# ----------- 3. Create YEAR variable (needed for Task 2) -------------

# FL_DATE is stored as character, so checking its class first
class(flights.clean$FL_DATE)

# convert the character to a proper date (format is yyyy-mm-dd)
flights.clean$FL_DATE <- as.Date(flights.clean$FL_DATE)

# take the year from each date; format() gives it as text, as.numeric() makes it a number
flights.clean$YEAR <- as.numeric(format(flights.clean$FL_DATE, "%Y"))

# check the FL_DATE is now a Date
class(flights.clean$FL_DATE)

# number of flights in each year
table(flights.clean$YEAR)

# check the first and last flight dates in the data
range(flights.clean$FL_DATE)

# the data covers 2019 to 2023; the counts add up to 2,913,802
# 2020 has fewest flights and 2019 has the most
# these are counts in the sample, not the real total number of US flights
# the data runs from 1 Jan 2019 to 31 Aug 2023, so 2023 is only a partial year (8 months)

#--------------------
##### ANALYSIS #####
#--------------------

# ----------- Task 1: Study the flight delays (ARR_DELAY) -------------

# ----- 1a. Proportion of flights that were late and/or early -----

# number of flights in each group
n.flights <- nrow(flights.clean)
n.late <- sum(flights.clean$ARR_DELAY > 0)
n.early <- sum(flights.clean$ARR_DELAY < 0)
n.ontime <- sum(flights.clean$ARR_DELAY == 0)

# proportion of the flights in each group
print(c(late = n.late / n.flights,
        early = n.early / n.flights,
        ontime = n.ontime / n.flights))

# 33.6% of flights were late (arrived after schedule)
# 64.6% of flights were early (arrived before schedule)
# 1.8% of flights arrived on time (ARR_DELAY = 0), so they are neither late nor early
# a flight cannot be both late and early, so the three proportions add up to 1


# ----- 1b. Numerical and graphical summaries: delay time and early time separately -----

# delay time: minutes late, for late flights only (ARR_DELAY > 0)
delay.time <- flights.clean$ARR_DELAY[flights.clean$ARR_DELAY > 0]

# early time: minutes early, for early flights only (ARR_DELAY < 0)
# the minus sign turns negative values into positive minutes early,
# so that "10" means 10 minutes early and is easier to read in the report
early.time <- -flights.clean$ARR_DELAY[flights.clean$ARR_DELAY < 0]

# check the numerical summary of each group
summary(delay.time)
summary(early.time)

# box plots of both groups side by side
par(mfrow = c(1, 2))
boxplot(delay.time, main = "Delay Time (Late Flights)",
        ylab = "Minutes late", col = "lightblue")
boxplot(early.time, main = "Early Time (Early Flights)",
        ylab = "Minutes early", col = "lightgreen")
par(mfrow = c(1, 1))

# zoomed-in box plot of delay time: the y axis is limited to 0-120 minutes
# so the box and whiskers are visible 
boxplot(delay.time, main = "Delay Time (Late Flights), Zoomed In",
        ylab = "Minutes late", col = "lightblue", ylim = c(0, 120))

# histograms of both groups side by side, with mean and median lines
par(mfrow = c(1, 2))
hist(delay.time, main = "Delay Time (Late Flights)",
     xlab = "Minutes late", col = "lightblue")
abline(v = mean(delay.time), col = "blue", lty = 1)
abline(v = median(delay.time), col = "red", lty = "dashed")
legend("topright", legend = c("Mean", "Median"),
       col = c("blue", "red"), lty = c(1, 2), cex = 0.8)

hist(early.time, main = "Early Time (Early Flights)",
     xlab = "Minutes early", col = "lightgreen")
abline(v = mean(early.time), col = "blue", lty = 1)
abline(v = median(early.time), col = "red", lty = "dashed")
legend("topright", legend = c("Mean", "Median"),
       col = c("blue", "red"), lty = c(1, 2), cex = 0.8)
par(mfrow = c(1, 1))

# zoomed-in histogram of delay time: only delays up to 120 minutes are shown
# so the shape is visible (the extreme delays stretch the full histogram)
hist(delay.time[delay.time <= 120],
     main = "Delay Time (Late Flights up to 120 min), Zoomed In",
     xlab = "Minutes late", col = "lightblue")
abline(v = mean(delay.time), col = "blue", lty = 1)
abline(v = median(delay.time), col = "red", lty = "dashed")
legend("topright", legend = c("Mean", "Median"),
       col = c("blue", "red"), lty = c(1, 2), cex = 0.8)

# proportion of late flights that are left out of the zoomed histogram
sum(delay.time > 120) / length(delay.time)

# about 7.0% of late flights were more than 120 minutes late
# these are left out of the zoomed graphs, which show the other 93%


# ----- 1c. Right measures of centrality and dispersion -----

# function that chooses the right measures of centrality and dispersion
# it returns median and IQR if skewness is above 2 or below -2, or if there are outliers
# (1.5 IQR rule); otherwise it returns mean and sd
# it also returns the fences, and the number and proportion of outliers
get.statistics <- function(x) {
  
  # quartiles, fences and number of outliers (1.5 IQR rule)
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr <- IQR(x)
  lower <- q1 - 1.5 * iqr
  upper <- q3 + 1.5 * iqr
  n.outliers <- sum(x < lower | x > upper)
  
  # check skewness
  skew <- e1071::skewness(x)
  high.skew <- skew > 2 | skew < -2
  
  # choose the appropriate measures
  if (high.skew | n.outliers > 0) {
    measures <- list(median = median(x), IQR = iqr)
  } else {
    measures <- list(mean = mean(x), sd = sd(x))
  }
  
  return(list(measures = measures,
              skewness = skew,
              lower.fence = lower,
              upper.fence = upper,
              n.outliers = n.outliers,
              prop.outliers = n.outliers / length(x)))
}

# apply the function to late flights and to early flights
delay.stats <- get.statistics(delay.time)
early.stats <- get.statistics(early.time)

# measures chosen by the function, and skewness
print(delay.stats[c("measures", "skewness")])
print(early.stats[c("measures", "skewness")])

# late flights: skewness is 7.97 (above 2), so median (17 min) and IQR (37 min) are the right measures
# the mean would be misleading because a long tail of very long delays pulls it up to 39.75 min

# early flights: skewness is 0.89, which is not high, but the group has outliers (see 1d)
# so median (13 min) and IQR (12 min) are also the right measures here

# ----- 1d. Outliers -----

# fences and number of outliers (1.5 IQR rule)
print(delay.stats[c("lower.fence", "upper.fence", "n.outliers", "prop.outliers")])
print(early.stats[c("lower.fence", "upper.fence", "n.outliers", "prop.outliers")])

# the 1.5 IQR rule gives an upper fence of 98.5 min for late flights and 37 min for early flights
# 94,494 late flights (9.7% of late flights) were more than 98.5 min late, so they are outliers
# 27,312 early flights (1.5% of early flights) were more than 37 min early, so they are outliers
# there are no outliers on the low side in either group
# these are real flights (not data errors), so they are kept in the analysis


# ----- 1e. Brief statement of findings -----

# 33.6% of flights arrived late, 64.6% arrived early and 1.8% arrived exactly on time
# late flights: the median delay is 17 min (IQR 37 min), but the distribution is strongly
# right-skewed (skewness 7.97), so a long tail of very long delays (up to 2934 min) pulls the mean up to 39.75 min
# early flights: the median is 13 min early (IQR 12 min), and the largest value is 96 min,
# so early arrivals are much more compact than delays
# outliers: 9.7% of late flights and 1.5% of early flights are outliers, all on the high side
# median and IQR are the right measures for both groups because of the outliers
# (and for delays also because of the high skewness)


# ----- 1f. How well do US airlines follow the schedule? -----

# proportion of flights that arrived on time or early (ARR_DELAY of 0 or less)
(n.early + n.ontime) / n.flights

# proportion of all flights that were extreme delays (more than 98.5 min, the outlier fence)
delay.stats$n.outliers / n.flights

# US airlines follow the schedule fairly well overall, but not perfectly
# 66.4% of flights arrived on time or early
# the typical flight arrived 7 minutes before schedule (median ARR_DELAY = -7)
# 33.6% of flights were late, but half of the late flights were 17 minutes late or less
# extreme delays (more than 98.5 min, up to 2934 min) affect about 3.2% of all flights
# so most delays are short, and a small share of flights have very long delays
# cautions: early arrivals may partly reflect extra time built into schedules, and the
# cancelled or diverted flights (about 2.9%) were removed, so this slightly flatters the airlines


# ----------- Task 2: Delay time by YEAR (combined boxplot) -----------

# ----- 2a. Combined boxplot of delay time by year -----

# delay time means late flights only (ARR_DELAY > 0), as in Task 1; the YEAR column is kept
flight.late <- flights.clean[flights.clean$ARR_DELAY > 0, ]

# combined box plot of delay time for each year
boxplot(ARR_DELAY ~ YEAR, data = flight.late,
        main = "Delay Time of Late Flights by Year",
        xlab = "Year", ylab = "Minutes late",
        col = "coral")

# zoomed in version: the y axis is limited to 0-120 minutes so the boxes are visible
boxplot(ARR_DELAY ~ YEAR, data = flight.late,
        main = "Delay Time of Late Flights by Year, Zoomed In",
        xlab = "Year", ylab = "Minutes late",
        col = "coral", ylim = c(0, 120))

# ----- 2b. Patterns: does any year stand out? -----

# summary of delay time (late flights only) for each year
# n.late is the number of late flights in that year (not all flights)
flight.late %>%
  group_by(YEAR) %>%
  summarise(n.late = n(),
            Q1 = quantile(ARR_DELAY, 0.25),
            median = median(ARR_DELAY),
            mean = mean(ARR_DELAY),
            Q3 = quantile(ARR_DELAY, 0.75),
            max = max(ARR_DELAY))

# share of all flights that were late, for each year  
flights.clean %>%
  group_by(YEAR) %>%
  summarise(prop.late = mean(ARR_DELAY > 0))

# 2020 stands out: it has the lowest median, mean and Q3, and the lowest share of late flights (21.8%)

# ----- 2c. Brief statement of findings -----

# the distribution of delay time is similar in all years: strongly right-skewed,
# with a median of 12 to 19 min and many outliers
# 2020 stands out: shorter delays (median 12 min, Q3 31 min) and the lowest share
# of late flights (21.8%, against 34.4% in 2019)
# after 2020 both measures rise each year: the share of late flights goes from 32.7% in 2021
# to 37.3% in 2022 and 39.6% in 2023, and the median delay from 16 to 18 to 19 min
# 2023 has the worst figures, although it has only 8 months of data

# ----- 2d. Plausible explanation -----

# 2020 was the first year of the COVID-19 pandemic, when travel restrictions and
# lockdowns greatly reduced the number of flights, so airports and airspace were less crowded
# fewer flights could mean fewer and shorter delays
# the share of late flights rising after 2020 matches air travel recovering, and delays in 2022 and 2023
# may also reflect crowded airports and staff shortages, but the data alone cannot prove the cause

# ----------- Task 3: Delay time by airline (best vs worst) -----------

# ----- 3a. Combined boxplot of ARR_DELAY by airline -----

# summary of ARR_DELAY for each airline (all flights, early and late)
# sorted from the smallest median (best at the top) to the largest median 
airline.summary <- flights.clean %>%
  group_by(AIRLINE) %>%
  summarise(n.flights = n(),
            Q1 = quantile(ARR_DELAY, 0.25),
            median = median(ARR_DELAY),
            Q3 = quantile(ARR_DELAY, 0.75),
            mean = mean(ARR_DELAY)) %>%
  arrange(median)

# show all 18 airlines
print(airline.summary)

# combined box of ARR_DELAY (early and late flights) for all 18 airlines
# airlines are in the order of the table above, best (lowest median) at the top
# horizontal boxes and extra left margin so the long airline names fit
par(mar = c(5, 12, 4, 2))
boxplot(ARR_DELAY ~ factor(AIRLINE, levels = rev(airline.summary$AIRLINE)),
        data = flights.clean, horizontal = TRUE, las = 1, cex.axis = 0.7,
        main = "Arrival Delay by Airline",
        xlab = "Minutes (negative = early)", ylab = "",
        col = "pink", ylim = c(-60, 120))
abline(v = 0, col = "red", lty = "dashed")
par(mar = c(5, 4, 4, 2) + 0.1)

# the x axis is limited to about -60 to 120 minutes, so the most extreme delays are not shown

# ----- 3b. Best and worst airline: numerical and graphical summaries -----

# the airline summary above was used to select the best and worst airline
# best: Endeavor Air (lowest median, -11 min, and lowest mean, -1.26 min)
# worst: Allegiant Air; its median (-2 min) ties with Hawaiian Airlines, so the tie is broken
# by the late side: Allegiant has a higher Q3 (16 vs 7 min) and the highest mean (13.3 min)
# both airlines have enough flights (Endeavor 109,848 and Allegiant 50,179)

# flights of the two chosen airlines only
flights.two <- flights.clean %>%
  filter(AIRLINE %in% c("Endeavor Air Inc.", "Allegiant Air"))

# check that only two airlines are left and how many flights each has
table(flights.two$AIRLINE)

# numerical summary of the two airlines
flights.two %>%
  group_by(AIRLINE) %>%
  summarise(n.flights = n(),
            prop.late = mean(ARR_DELAY > 0),
            prop.early = mean(ARR_DELAY < 0),
            Q1 = quantile(ARR_DELAY, 0.25),
            median = median(ARR_DELAY),
            Q3 = quantile(ARR_DELAY, 0.75),
            IQR = IQR(ARR_DELAY),
            mean = mean(ARR_DELAY))

# Allegiant: 43.8% of flights were late, against 23.3% for Endeavor
# Endeavor: 75.1% of flights arrived early, against 53.9% for Allegiant


# box plot comparing the worst (Allegiant, coral) and the best (Endeavor, green) airline
# red dashed line at 0 = arriving exactly on schedule; y axis limited to about -60 to 120 minutes
boxplot(ARR_DELAY ~ AIRLINE, data = flights.two,
        main = "Arrival Delay: Best vs Worst Airline",
        xlab = "", ylab = "Minutes (negative = early)",
        col = c("coral", "lightgreen"), ylim = c(-60, 120))
abline(h = 0, col = "red", lty = "dashed")



# ----- 3c. Brief statement of findings -----

# Endeavor Air is the best airline and Allegiant Air is the worst, judged by the median arrival delay
# a typical Endeavor flight arrived 11 min early (median -11), 75.1% of its flights arrived early and only 23.3% were late
# a typical Allegiant flight arrived only 2 min early (median -2), and 43.8% of its flights were late
# so Allegiant flights are late almost twice as often as Endeavor flights
# Allegiant arrival times are also less consistent: the IQR is 28 min, against 18 min for Endeavor
# the mean of Allegiant (13.3 min late) is far above its median, which shows a long tail of big delays
# the differences may partly reflect different routes and flight lengths, which this analysis does not separate

# ----------- Task 4: Delay vs distance (random sample of 1000 flights) -----------

# ----- 4a. Random sample and scatterplot -----

# set.seed makes the random sample the same every time the script is run,
# so the results in the report match the script
set.seed(2018)

# random sample of 1000 flights from all flights (early and late)
flights.sample <- slice_sample(flights.clean, n = 1000)

# check that the sample has 1000 rows
dim(flights.sample)

# scatterplot of arrival delay against flight distance for the 1000 sample flights
# semi-transparent points, so overlapping points are still visible
plot(flights.sample$DISTANCE, flights.sample$ARR_DELAY,
     main = "Arrival Delay vs Flight Distance (random sample of 1000 flights)",
     xlab = "Distance (miles)", ylab = "Arrival delay (minutes, negative = early)",
     pch = 16, cex = 0.6, col = rgb(0, 0, 1, 0.4))

# red dashed line at 0 = arriving exactly on schedule
abline(h = 0, col = "red", lty = "dashed")

# zoomed-in scatterplot: the y axis is limited to -100 to 150 minutes  
# so both early and late flights are visible (a few extreme delays are not shown)  
plot(flights.sample$DISTANCE, flights.sample$ARR_DELAY,   
     main = "Arrival Delay vs Flight Distance, Zoomed In",  
     xlab = "Distance (miles)", ylab = "Arrival delay (minutes, negative = early)",  
     pch = 16, cex = 0.6, col = rgb(0, 0, 1, 0.4), ylim = c(-100, 150)) 
abline(h = 0, col = "red", lty = "dashed")   

# ----- 4b. Patterns -----

# exact values for describing the plot
summary(flights.sample$ARR_DELAY)

# the most delayed flight in the sample and its distance
flights.sample[which(flights.sample$ARR_DELAY == max(flights.sample$ARR_DELAY)),
               c("DISTANCE", "ARR_DELAY")]

# number of sampled flights with a delay of more than 150 minutes (left out of the zoomed plot)
sum(flights.sample$ARR_DELAY > 150)

# correlation between distance and arrival delay in the sample
# (a number from -1 to 1: near 0 means no straight-line relationship)
cor(flights.sample$DISTANCE, flights.sample$ARR_DELAY)

# the correlation is -0.045, very close to 0, so there is almost no straight-line relationship
# the dots form a flat cloud around 0 minutes, with no rise or fall as distance grows
# the largest delay in the sample is 703 min on a 405 mile flight
# 19 of the 1000 flights were more than 150 min late and are not shown in the zoomed plot

# ----- 4c. Brief statement of findings -----

# the scatterplot shows no clear pattern between flight distance and arrival delay
# the points form a flat cloud around 0 minutes and the correlation is -0.045, very close to zero
# so longer flights are not noticeably more or less late than shorter flights
# most sampled flights arrived early (median -5 min), with a few extreme delays, the largest 703 min
# the extreme delays appear at short and medium distances, but that is where most sampled flights are
# this is one random sample of 1000 flights, so the exact numbers would change slightly in another sample