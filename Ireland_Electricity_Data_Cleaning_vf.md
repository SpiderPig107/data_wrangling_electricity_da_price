Ireland_Electricity_Market_v.1.0
================
2026-01-03

Import required libraries

``` r
# install.packages("forecast")
# install.packages("ggfortify")
library(readxl)
library(dplyr)
```

    ## 
    ## Attaching package: 'dplyr'

    ## The following objects are masked from 'package:stats':
    ## 
    ##     filter, lag

    ## The following objects are masked from 'package:base':
    ## 
    ##     intersect, setdiff, setequal, union

``` r
library(tidyr)
library(lubridate)
```

    ## 
    ## Attaching package: 'lubridate'

    ## The following objects are masked from 'package:base':
    ## 
    ##     date, intersect, setdiff, union

``` r
library(readr)
library(xts)
```

    ## Loading required package: zoo

    ## 
    ## Attaching package: 'zoo'

    ## The following objects are masked from 'package:base':
    ## 
    ##     as.Date, as.Date.numeric

    ## 
    ## ######################### Warning from 'xts' package ##########################
    ## #                                                                             #
    ## # The dplyr lag() function breaks how base R's lag() function is supposed to  #
    ## # work, which breaks lag(my_xts). Calls to lag(my_xts) that you type or       #
    ## # source() into this session won't work correctly.                            #
    ## #                                                                             #
    ## # Use stats::lag() to make sure you're not using dplyr::lag(), or you can add #
    ## # conflictRules('dplyr', exclude = 'lag') to your .Rprofile to stop           #
    ## # dplyr from breaking base R's lag() function.                                #
    ## #                                                                             #
    ## # Code in packages is not affected. It's protected by R's namespace mechanism #
    ## # Set `options(xts.warn_dplyr_breaks_lag = FALSE)` to suppress this warning.  #
    ## #                                                                             #
    ## ###############################################################################

    ## 
    ## Attaching package: 'xts'

    ## The following objects are masked from 'package:dplyr':
    ## 
    ##     first, last

``` r
library(zoo)
library(forecast)
```

    ## Registered S3 method overwritten by 'quantmod':
    ##   method            from
    ##   as.zoo.data.frame zoo

``` r
library(ggplot2)
library(ggfortify)
```

    ## Registered S3 methods overwritten by 'ggfortify':
    ##   method                 from    
    ##   autoplot.Arima         forecast
    ##   autoplot.acf           forecast
    ##   autoplot.ar            forecast
    ##   autoplot.bats          forecast
    ##   autoplot.decomposed.ts forecast
    ##   autoplot.ets           forecast
    ##   autoplot.forecast      forecast
    ##   autoplot.stl           forecast
    ##   autoplot.ts            forecast
    ##   fitted.ar              forecast
    ##   fortify.ts             forecast
    ##   residuals.ar           forecast

Import dataset

``` r
wholesale_data_master <- read.csv("Ireland.csv")
gen_2018_2019_master <- read_xlsx("2018_2019_System_Data_Ireland.xlsx")
gen_2020_2021_master <- read_xlsx("2020_2021_System_Data_Ireland.xlsx")
gen_2022_2023_master <- read_xlsx("2022_2023_System_Data_Ireland.xlsx")
gen_2024_master <- read_xlsx("2024_System_Data_Ireland.xlsx")
gen_2025_master <- read_xlsx("2025_System_Data_Ireland_until_Nov.xlsx")
```

## Data Cleaning

First filter: Select only IE columns

``` r
colnames(wholesale_data_master) # To keep: 1) Datetime..Local; 2) Price..EUR.MWhe
```

    ## [1] "Country"          "ISO3.Code"        "Datetime..UTC."   "Datetime..Local."
    ## [5] "Price..EUR.MWhe."

``` r
# First filter: keep the ones that has IE in it.
gen_list <- list(y2018_2019 = gen_2018_2019_master,
                 y2020_2021 = gen_2020_2021_master, 
                 y2022_2023 = gen_2022_2023_master, 
                 y2024 = gen_2024_master, 
                 y2025 = gen_2025_master)

gen_ie_only <- list()

for (name in names(gen_list)) {
  gen_ie_only[[name]] <- gen_list[[name]] %>% 
    select(DateTime, contains("IE"))
}

gen_ie_master <- bind_rows(gen_ie_only) # Master file that contains all generation information for Ireland (IE)
```

Second Filter: Select only the columns necessary for analysis

``` r
gen_ie_relevant <- gen_ie_master %>% 
  select("DateTime", "IE Generation", "IE Demand", "IE Wind Availability", "IE Wind Generation") %>%
  rename(timestamp = "DateTime", 
         generation = "IE Generation", 
         demand = "IE Demand", 
         wind_availability = "IE Wind Availability",
         wind_generation = "IE Wind Generation") %>% 
  mutate(timestamp = as.POSIXct(timestamp, format = "%Y-%m-%d %H:%M:%S")) 
```

Third Filter: Remove duplicated timestamps and convert to xts

``` r
sum(duplicated(gen_ie_relevant$timestamp)) 
```

    ## [1] 32

``` r
gen_ie_relevant[duplicated(gen_ie_relevant$timestamp), ]
```

    ## # A tibble: 32 × 5
    ##    timestamp           generation demand wind_availability wind_generation
    ##    <dttm>                   <dbl>  <dbl>             <dbl>           <dbl>
    ##  1 2018-10-28 01:00:00      2706.  2618.             1006.            999.
    ##  2 2018-10-28 01:15:00      2691.  2592.             1030.           1020.
    ##  3 2018-10-28 01:30:00      2678.  2574.             1055.           1043.
    ##  4 2018-10-28 01:45:00      2662.  2556.             1031.           1018.
    ##  5 2019-10-27 01:00:00      2687.  2655.             1040.           1026.
    ##  6 2019-10-27 01:15:00      2636.  2620.              988.            977.
    ##  7 2019-10-27 01:30:00      2611.  2587.              999.            989.
    ##  8 2019-10-27 01:45:00      2610.  2570.             1023.           1014.
    ##  9 2020-10-25 01:00:00      2945.  2607.             2894.           1918.
    ## 10 2020-10-25 01:15:00      2956.  2578.             2911.           1921.
    ## # ℹ 22 more rows

``` r
# There are duplicated timestamps, which caused the xts index to look weird. We will keep the first ones it sees and delete the rest.

gen_ie_xts <- gen_ie_relevant %>% 
  distinct(timestamp, .keep_all = TRUE) %>% 
  { as.xts(.[ , -1], order.by = .$timestamp) }
```

Fourth Filter: Check if there are any rows with NAs

``` r
colSums(is.na(gen_ie_xts))
```

    ##        generation            demand wind_availability   wind_generation 
    ##                 0                 0                 0                 0

``` r
# No NAs
```

Fifth Filter: Keep only rows where the minute is exactly 00 (hourly
peridocity)

``` r
periodicity(gen_ie_xts) # 15 min periodicity. We need it to be hourly only
```

    ## 15 minute periodicity from 2018-01-01 to 2025-11-30 23:45:00

``` r
# Filter for exactly the start of the hour
gen_ie_hourly_xts <- gen_ie_xts[format(index(gen_ie_xts), "%M:%S") == "00:00"]

periodicity(gen_ie_hourly_xts)
```

    ## Hourly periodicity from 2018-01-01 to 2025-11-30 23:00:00

``` r
# Data is clean
```

## Clean wholesale_master_data

Join gen_ie_hourly_xts with wholesale_master_data

``` r
# Change the names of the columns and select relevant ones only
colnames(wholesale_data_master)
```

    ## [1] "Country"          "ISO3.Code"        "Datetime..UTC."   "Datetime..Local."
    ## [5] "Price..EUR.MWhe."

``` r
wholesale_trimmed <- wholesale_data_master %>% 
  rename(timestamp = "Datetime..Local.", 
         price_EUR_MWhe = "Price..EUR.MWhe.") %>% 
  mutate(timestamp = as.POSIXct(timestamp, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>% 
  select("timestamp", "price_EUR_MWhe") 

# Check if there are duplicated rows or NAs
sum(duplicated(wholesale_trimmed)) # 0. No duplicated rows.
```

    ## [1] 0

``` r
colSums(is.na(wholesale_trimmed)) # 0. No NAs.
```

    ##      timestamp price_EUR_MWhe 
    ##              0              0

``` r
# Check if timestamps have duplicates
sum(duplicated(wholesale_trimmed$timestamp)) # There are duplicated timestamps
```

    ## [1] 8

``` r
wholesale_trimmed[duplicated(wholesale_trimmed$timestamp), ] # There are the duplicated timestamps. We will keep the first ones it sees and delete the rest.
```

    ##                 timestamp price_EUR_MWhe
    ## 628   2018-10-28 01:00:00          61.23
    ## 9364  2019-10-27 01:00:00          42.40
    ## 18100 2020-10-25 01:00:00         -25.00
    ## 27004 2021-10-31 01:00:00         170.43
    ## 35740 2022-10-30 01:00:00          93.27
    ## 44476 2023-10-29 01:00:00          83.52
    ## 53212 2024-10-27 01:00:00         111.58
    ## 61948 2025-10-26 01:00:00           5.04

``` r
wholesale_xts <- wholesale_trimmed %>% 
  distinct(timestamp, .keep_all = TRUE) %>% 
  {as.xts(.[ ,-1], order.by = .$timestamp)}
```

Merge gen_ie_hourly_xts with wholesale_master_data and match the dates

``` r
periodicity(gen_ie_hourly_xts)
```

    ## Hourly periodicity from 2018-01-01 to 2025-11-30 23:00:00

``` r
periodicity(wholesale_xts)
```

    ## Hourly periodicity from 2018-10-01 23:00:00 to 2026-01-02 22:00:00

``` r
# start_date: 2018-10-01 23:00:00
# end_date: 2025-11-30 23:00:00

gen_subset <- gen_ie_hourly_xts["2018-10-01 23:00:00/2025-11-30 23:00:00"]
price_subset <- wholesale_xts["2018-10-01 23:00:00/2025-11-30 23:00:00"]

ireland_data <- merge(gen_subset, price_subset, join = "inner")

names(ireland_data) <- c("generation_MW", "demand_MW", "wind_availability_MW", 
                         "wind_generation_MW", "spot_price_EUR_MWh")
```

Export cleaned dataset as csv file

``` r
export_df <- fortify(ireland_data) %>% # to make index column become a real column
  as.data.frame() %>% 
  rename(timestamp = Index)

write.csv(export_df, file = "Ireland_Cleaned_Data.csv", row.names = FALSE)
```
