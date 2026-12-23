# US Flight Data Analysis in R

Exploratory analysis of a sample of **3,000,000 US flights (January 2019 to August 2023)**, written in R. The project looks at arrival delays, airlines, airports, delay causes and flight times, and was completed in two parts for the course *MATH 2018 R for Data Analytics* at Adelaide University.

**Tools:** R, dplyr, tidyr, ggplot2, e1071

## Data

The data comes from the US Department of Transportation, Bureau of Transportation Statistics (bts.gov). Each row is one flight, with 32 columns. The data file (`flights_sample_3m.csv`) is not included in this repository because of its size.

## Project structure

```
us-flight-data-analysis-r/
├── part1_arrival_delays/
│   ├── flight_delays_part1.R
│   └── flight_delays_part1_report.pdf
└── part2_flight_activity/
    ├── flight_delays_analysis.R
    └── flight_delays_report.pdf
```

## Part 1: Arrival delays

**Questions:** How often do flights arrive late or early, how long are the delays, and do they differ by year, airline and distance?

**Key findings**
- After removing 86,198 cancelled or diverted flights, 2,913,802 flights were analysed. Of these, **33.6% arrived late**, **64.6% arrived early** and 1.8% arrived on time.
- Late flights have a long tail: the median delay was 17 minutes, but the mean was 39.75 minutes, with delays of up to 2,934 minutes. The median and IQR are the better measures here.
- **2020 stood out**: only 21.8% of flights were late (34.4% in 2019). The share of late flights then rose each year to 39.6% in 2023 (which covers 8 months only).
- **Endeavor Air** was the best airline (23.3% of flights late) and **Allegiant Air** the worst (43.8% late).
- Distance had almost no link with arrival delay (correlation -0.045).

## Part 2: Flight activity and delay causes

**Questions:** How did flight numbers change, which airports are busiest, what causes delays, and does distance predict air time?

**Key findings**
- Flights dropped about **37% in 2020** (757,673 to 479,350), which fits the COVID-19 travel restrictions, and had not returned to 2019 levels by 2022.
- **Southwest Airlines** operated the most flights (576,470). **Atlanta (ATL)** was the busiest airport, averaging 180 flights per day.
- **Carrier delays** were the most common cause (296,951 delays), but **weather delays were the longest** on average (67.7 minutes).
- Distance and air time are very strongly related (correlation 0.984). The fitted model is: air time = 17.91 + 0.1164 × distance, with R² = 0.968.

**LinkedIn summary:** [5 years, 3 million flights, 4 findings (visual summary of Part 2)](https://www.linkedin.com/feed/update/urn:li:activity:7533810645075632128/)

<table>
  <tr>
    <td><img src="images/part2-slide2-covid.png" alt="Cover slide: What I Found in 3,000,000 Flights" width="280"></td>
    <td><img src="images/part2-covid.png" alt="COVID-19 crashed air travel" width="280"></td>
    <td><img src="images/part2-slide3-southwest.png" alt="Southwest dominated the skies" width="280"></td>
  </tr>
  <tr>
    <td><img src="images/part2-slide4-weather.png" alt="Weather delays hit the hardest" width="280"></td>
    <td><img src="images/part2-slide5-distance.png" alt="Distance predicts air time" width="280"></td>
    <td></td>
  </tr>
</table>

## A note on the numbers

Part 1 removed cancelled and diverted flights, while Part 2 counts all 3,000,000 flights. So yearly flight counts differ between the two reports (for example, 742,096 flights in 2019 in Part 1 and 757,673 in Part 2). This is expected.

## How to run

1. Download the dataset and save it as `flights_sample_3m.csv` in the same folder as the script.
2. Open the script in RStudio.
3. Go to **Session > Set Working Directory > To Source File Location**.
4. Run the whole script from top to bottom.

Install any missing packages first, for example `install.packages(c("dplyr", "tidyr", "ggplot2", "e1071"))`.

## Author

Ayesha Siddiqa, Bachelor of Data Analytics, Adelaide University
[LinkedIn](https://www.linkedin.com/in/ayesha-siddiqa-148064327/) · [GitHub](https://github.com/Ayesha-1095)
