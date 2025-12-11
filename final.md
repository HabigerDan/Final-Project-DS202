Divvy Bike Share: January 2024
================
Daniel Habiger

## Introduction

The goal of this project is to explore Divvy bike share rides in Chicago
for **January 2024**.  
We want to better understand when people ride, who is riding, and how
ride patterns differ.

In this report, we will look at questions like:

1.  When are Divvy rides most common during the day and week?
2.  How do **members** and **casual riders** differ in trip duration and
    distance?
3.  What bike types are most popular, and does that differ by rider
    type?
4.  What are the most popular start stations?

We will load, clean, and explore the data, and then summarize our main
findings.

## Setup

``` r
library(tidyverse)
library(lubridate)
```

## Data

### Data source

The data come from the public Divvy system data.  
We use a single file for January 2024:

- `202401-divvy-tripdata.csv`

Each row is one ride.

### Load and inspect the raw data

``` r
divvy <- read_csv("202401-divvy-tripdata.csv")
```

    ## Rows: 144873 Columns: 13
    ## ── Column specification ────────────────────────────────────────────────────────
    ## Delimiter: ","
    ## chr  (7): ride_id, rideable_type, start_station_name, start_station_id, end_...
    ## dbl  (4): start_lat, start_lng, end_lat, end_lng
    ## dttm (2): started_at, ended_at
    ## 
    ## ℹ Use `spec()` to retrieve the full column specification for this data.
    ## ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
# If dates are stored as character, convert to datetime
if (is.character(divvy$started_at)) {
  divvy <- divvy %>%
    mutate(
      started_at = ymd_hms(started_at),
      ended_at   = ymd_hms(ended_at)
    )
}

glimpse(divvy)
```

    ## Rows: 144,873
    ## Columns: 13
    ## $ ride_id            <chr> "C1D650626C8C899A", "EECD38BDB25BFCB0", "F4A9CE7806…
    ## $ rideable_type      <chr> "electric_bike", "electric_bike", "electric_bike", …
    ## $ started_at         <dttm> 2024-01-12 15:30:27, 2024-01-08 15:45:46, 2024-01-…
    ## $ ended_at           <dttm> 2024-01-12 15:37:59, 2024-01-08 15:52:59, 2024-01-…
    ## $ start_station_name <chr> "Wells St & Elm St", "Wells St & Elm St", "Wells St…
    ## $ start_station_id   <chr> "KA1504000135", "KA1504000135", "KA1504000135", "TA…
    ## $ end_station_name   <chr> "Kingsbury St & Kinzie St", "Kingsbury St & Kinzie …
    ## $ end_station_id     <chr> "KA1503000043", "KA1503000043", "KA1503000043", "13…
    ## $ start_lat          <dbl> 41.90327, 41.90294, 41.90295, 41.88430, 41.94880, 4…
    ## $ start_lng          <dbl> -87.63474, -87.63444, -87.63447, -87.63396, -87.675…
    ## $ end_lat            <dbl> 41.88918, 41.88918, 41.88918, 41.92182, 41.88918, 4…
    ## $ end_lng            <dbl> -87.63851, -87.63851, -87.63851, -87.64414, -87.638…
    ## $ member_casual      <chr> "member", "member", "member", "member", "member", "…

``` r
head(divvy)
```

    ## # A tibble: 6 × 13
    ##   ride_id          rideable_type started_at          ended_at           
    ##   <chr>            <chr>         <dttm>              <dttm>             
    ## 1 C1D650626C8C899A electric_bike 2024-01-12 15:30:27 2024-01-12 15:37:59
    ## 2 EECD38BDB25BFCB0 electric_bike 2024-01-08 15:45:46 2024-01-08 15:52:59
    ## 3 F4A9CE78061F17F7 electric_bike 2024-01-27 12:27:19 2024-01-27 12:35:19
    ## 4 0A0D9E15EE50B171 classic_bike  2024-01-29 16:26:17 2024-01-29 16:56:06
    ## 5 33FFC9805E3EFF9A classic_bike  2024-01-31 05:43:23 2024-01-31 06:09:35
    ## 6 C96080812CD285C5 classic_bike  2024-01-07 11:21:24 2024-01-07 11:30:03
    ## # ℹ 9 more variables: start_station_name <chr>, start_station_id <chr>,
    ## #   end_station_name <chr>, end_station_id <chr>, start_lat <dbl>,
    ## #   start_lng <dbl>, end_lat <dbl>, end_lng <dbl>, member_casual <chr>

``` r
colSums(is.na(divvy))
```

    ##            ride_id      rideable_type         started_at           ended_at 
    ##                  0                  0                  0                  0 
    ## start_station_name   start_station_id   end_station_name     end_station_id 
    ##              19165              19165              20749              20749 
    ##          start_lat          start_lng            end_lat            end_lng 
    ##                  0                  0                288                288 
    ##      member_casual 
    ##                  0

``` r
summary(divvy)
```

    ##    ride_id          rideable_type        started_at                 
    ##  Length:144873      Length:144873      Min.   :2024-01-01 00:00:39  
    ##  Class :character   Class :character   1st Qu.:2024-01-06 19:27:53  
    ##  Mode  :character   Mode  :character   Median :2024-01-13 18:30:35  
    ##                                        Mean   :2024-01-16 07:38:03  
    ##                                        3rd Qu.:2024-01-25 21:03:03  
    ##                                        Max.   :2024-01-31 23:59:40  
    ##                                                                     
    ##     ended_at                   start_station_name start_station_id  
    ##  Min.   :2024-01-01 00:04:20   Length:144873      Length:144873     
    ##  1st Qu.:2024-01-06 19:41:11   Class :character   Class :character  
    ##  Median :2024-01-13 18:47:51   Mode  :character   Mode  :character  
    ##  Mean   :2024-01-16 07:53:07                                        
    ##  3rd Qu.:2024-01-25 21:26:12                                        
    ##  Max.   :2024-02-02 00:01:21                                        
    ##                                                                     
    ##  end_station_name   end_station_id       start_lat       start_lng     
    ##  Length:144873      Length:144873      Min.   :41.65   Min.   :-87.84  
    ##  Class :character   Class :character   1st Qu.:41.88   1st Qu.:-87.66  
    ##  Mode  :character   Mode  :character   Median :41.89   Median :-87.64  
    ##                                        Mean   :41.90   Mean   :-87.65  
    ##                                        3rd Qu.:41.93   3rd Qu.:-87.63  
    ##                                        Max.   :42.07   Max.   :-87.53  
    ##                                                                        
    ##     end_lat         end_lng       member_casual     
    ##  Min.   :41.63   Min.   :-87.86   Length:144873     
    ##  1st Qu.:41.88   1st Qu.:-87.66   Class :character  
    ##  Median :41.89   Median :-87.64   Mode  :character  
    ##  Mean   :41.90   Mean   :-87.65                     
    ##  3rd Qu.:41.93   3rd Qu.:-87.63                     
    ##  Max.   :42.07   Max.   :-87.46                     
    ##  NA's   :288     NA's   :288

``` r
unique(divvy$rideable_type)
```

    ## [1] "electric_bike" "classic_bike"

``` r
unique(divvy$member_casual)
```

    ## [1] "member" "casual"

## Data cleaning

We do the following cleaning steps:

- Remove rides with missing station names or coordinates  
- Compute trip length in minutes  
- Drop rides that are too short (\< 1 minute) or too long (\> 24
  hours)  
- Create date / time fields (date, hour, day of week, weekend vs
  weekday)  
- Create a simple “time of day” label  
- Approximate straight-line trip distance in miles (using
  latitude/longitude)

``` r
divvy_clean <- divvy %>%
  # Keep only rows with station names and coordinates
  filter(
    !is.na(start_station_name),
    !is.na(end_station_name),
    !is.na(start_lat),
    !is.na(start_lng),
    !is.na(end_lat),
    !is.na(end_lng)
  ) %>%
  
  # Trip duration in minutes
  mutate(
    trip_duration_min = as.numeric(difftime(ended_at, started_at, units = "mins"))
  ) %>%
  
  # Drop negative or very short/long trips
  filter(trip_duration_min >= 1, trip_duration_min <= 1440) %>%
  
  # Date/time parts
  mutate(
    date        = as.Date(started_at),
    hour        = hour(started_at),
    day_of_week = wday(started_at, label = TRUE, abbr = FALSE),
    day_num     = wday(started_at),
    is_weekend  = ifelse(day_num %in% c(1, 7), "Weekend", "Weekday")
  ) %>%
  
  # Time of day label
  mutate(
    time_of_day = case_when(
      hour >= 6  & hour < 12 ~ "Morning (6am-12pm)",
      hour >= 12 & hour < 18 ~ "Afternoon (12pm-6pm)",
      hour >= 18 & hour < 22 ~ "Evening (6pm-10pm)",
      TRUE                  ~ "Night (10pm-6am)"
    )
  ) %>%
  
  # Approximate distance in miles (Haversine)
  mutate(
    start_lat_rad = start_lat * pi / 180,
    end_lat_rad   = end_lat   * pi / 180,
    dlon_rad      = (end_lng - start_lng) * pi / 180,
    
    cos_val = cos(start_lat_rad) * cos(end_lat_rad) * cos(dlon_rad) +
              sin(start_lat_rad) * sin(end_lat_rad),
    
    # clamp to avoid floating point issues
    cos_val = pmin(pmax(cos_val, -1), 1),
    
    trip_distance_mi = 3959 * acos(cos_val)
  ) %>%
  
  # Drop helper columns
  select(-start_lat_rad, -end_lat_rad, -dlon_rad, -cos_val)

# Check how many rows we kept
n_original <- nrow(divvy)
n_clean    <- nrow(divvy_clean)

cat("Original rows:", n_original, "\n")
```

    ## Original rows: 144873

``` r
cat("Cleaned rows:", n_clean, "\n")
```

    ## Cleaned rows: 110910

``` r
cat("Rows removed:", n_original - n_clean, "\n\n")
```

    ## Rows removed: 33963

``` r
glimpse(divvy_clean)
```

    ## Rows: 110,910
    ## Columns: 21
    ## $ ride_id            <chr> "C1D650626C8C899A", "EECD38BDB25BFCB0", "F4A9CE7806…
    ## $ rideable_type      <chr> "electric_bike", "electric_bike", "electric_bike", …
    ## $ started_at         <dttm> 2024-01-12 15:30:27, 2024-01-08 15:45:46, 2024-01-…
    ## $ ended_at           <dttm> 2024-01-12 15:37:59, 2024-01-08 15:52:59, 2024-01-…
    ## $ start_station_name <chr> "Wells St & Elm St", "Wells St & Elm St", "Wells St…
    ## $ start_station_id   <chr> "KA1504000135", "KA1504000135", "KA1504000135", "TA…
    ## $ end_station_name   <chr> "Kingsbury St & Kinzie St", "Kingsbury St & Kinzie …
    ## $ end_station_id     <chr> "KA1503000043", "KA1503000043", "KA1503000043", "13…
    ## $ start_lat          <dbl> 41.90327, 41.90294, 41.90295, 41.88430, 41.94880, 4…
    ## $ start_lng          <dbl> -87.63474, -87.63444, -87.63447, -87.63396, -87.675…
    ## $ end_lat            <dbl> 41.88918, 41.88918, 41.88918, 41.92182, 41.88918, 4…
    ## $ end_lng            <dbl> -87.63851, -87.63851, -87.63851, -87.64414, -87.638…
    ## $ member_casual      <chr> "member", "member", "member", "member", "member", "…
    ## $ trip_duration_min  <dbl> 7.533333, 7.216667, 8.000000, 29.816667, 26.200000,…
    ## $ date               <date> 2024-01-12, 2024-01-08, 2024-01-27, 2024-01-29, 20…
    ## $ hour               <int> 15, 15, 12, 16, 5, 11, 14, 18, 14, 19, 7, 17, 17, 1…
    ## $ day_of_week        <ord> Friday, Monday, Saturday, Monday, Wednesday, Sunday…
    ## $ day_num            <dbl> 6, 2, 7, 2, 4, 1, 6, 5, 2, 4, 4, 4, 4, 6, 1, 4, 7, …
    ## $ is_weekend         <chr> "Weekday", "Weekday", "Weekend", "Weekday", "Weekda…
    ## $ time_of_day        <chr> "Afternoon (12pm-6pm)", "Afternoon (12pm-6pm)", "Af…
    ## $ trip_distance_mi   <dbl> 0.9927337, 0.9734835, 0.9741528, 2.6453176, 4.53273…

``` r
summary(divvy_clean$trip_duration_min)
```

    ##     Min.  1st Qu.   Median     Mean  3rd Qu.     Max. 
    ##    1.000    4.733    7.550   12.308   12.283 1426.450

``` r
summary(divvy_clean$trip_distance_mi)
```

    ##    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
    ##  0.0000  0.4965  0.7917  1.0673  1.3108 15.4753

### Variables used in this report

Key variables we will use:

- `rideable_type`: type of bike (classic / electric / docked)  
- `member_casual`: rider type (member or casual)  
- `trip_duration_min`: ride length in minutes  
- `trip_distance_mi`: straight-line distance in miles  
- `date`: calendar date of the ride  
- `hour`: hour of day (0–23) when the ride started  
- `day_of_week`: day name (Monday, Tuesday, …)  
- `is_weekend`: “Weekend” vs “Weekday”  
- `time_of_day`: Morning / Afternoon / Evening / Night  
- `start_station_name`: name of the starting station

## Results

### Question 1: When are Divvy rides most common?

#### Rides by hour of day

We first look at which hours of the day have the most rides.

``` r
divvy_clean %>%
  ggplot(aes(x = hour, fill = member_casual)) +
  geom_bar() +
  labs(
    title = "Rides by Hour of Day (January 2024)",
    x = "Hour of Day",
    y = "Number of Rides",
    fill = "Rider Type"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/rides-by-hour-1.png)<!-- -->

#### Rides by day of week

``` r
divvy_clean %>%
  ggplot(aes(x = day_of_week, fill = member_casual)) +
  geom_bar() +
  labs(
    title = "Rides by Day of Week",
    x = "Day of Week",
    y = "Number of Rides",
    fill = "Rider Type"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
```

![](final_files/figure-gfm/rides-by-day-of-week-1.png)<!-- -->

#### Weekend vs weekday

``` r
divvy_clean %>%
  count(is_weekend, member_casual) %>%
  group_by(is_weekend) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = is_weekend, y = prop, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Share of Rides on Weekdays vs Weekends",
    x = "",
    y = "Percent of Rides",
    fill = "Rider Type"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/weekend-vs-weekday-1.png)<!-- -->

### Question 2: How do members and casual riders differ?

#### Total rides and average duration

``` r
summary_member <- divvy_clean %>%
  group_by(member_casual) %>%
  summarise(
    num_rides       = n(),
    avg_duration    = round(mean(trip_duration_min), 2),
    median_duration = round(median(trip_duration_min), 2),
    avg_distance    = round(mean(trip_distance_mi, na.rm = TRUE), 2),
    .groups         = "drop"
  )

summary_member
```

    ## # A tibble: 2 × 5
    ##   member_casual num_rides avg_duration median_duration avg_distance
    ##   <chr>             <int>        <dbl>           <dbl>        <dbl>
    ## 1 casual            17370         15.6            8.07         0.98
    ## 2 member            93540         11.7            7.45         1.08

#### Trip duration by rider type

``` r
divvy_clean %>%
  ggplot(aes(x = member_casual, y = trip_duration_min, fill = member_casual)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 60)) +  # show up to 60 minutes for readability
  labs(
    title = "Trip Duration by Rider Type",
    x = "Rider Type",
    y = "Trip Duration (minutes)"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/duration-by-member-type-1.png)<!-- -->

#### Trip distance by rider type

``` r
divvy_clean %>%
  ggplot(aes(x = member_casual, y = trip_distance_mi, fill = member_casual)) +
  geom_boxplot() +
  coord_cartesian(ylim = c(0, 5)) +  # trim to short trips for a clearer view
  labs(
    title = "Trip Distance by Rider Type",
    x = "Rider Type",
    y = "Trip Distance (miles)"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/distance-by-member-type-1.png)<!-- -->

### Question 3: What bike types are used, and by whom?

``` r
divvy_clean %>%
  ggplot(aes(x = rideable_type, fill = member_casual)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Bike Type Preferences by Rider Type",
    x = "Bike Type",
    y = "Number of Rides",
    fill = "Rider Type"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/bike-type-preferences-1.png)<!-- -->

We can also look at percentages for each rider group.

``` r
divvy_clean %>%
  count(member_casual, rideable_type) %>%
  group_by(member_casual) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = rideable_type, y = prop, fill = member_casual)) +
  geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent_format()) +
  labs(
    title = "Share of Bike Types Within Each Rider Type",
    x = "Bike Type",
    y = "Percent of Rides",
    fill = "Rider Type"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/bike-type-share-1.png)<!-- -->

### Question 4: Where do most trips start?

``` r
top_start <- divvy_clean %>%
  count(start_station_name, sort = TRUE) %>%
  slice_head(n = 10)

top_start
```

    ## # A tibble: 10 × 2
    ##    start_station_name               n
    ##    <chr>                        <int>
    ##  1 Clinton St & Washington Blvd  1342
    ##  2 Kingsbury St & Kinzie St      1324
    ##  3 University Ave & 57th St      1242
    ##  4 Clinton St & Madison St       1179
    ##  5 Ellis Ave & 60th St           1138
    ##  6 Ellis Ave & 55th St            968
    ##  7 Clark St & Elm St              917
    ##  8 Larrabee St & Kingsbury St     898
    ##  9 Canal St & Adams St            869
    ## 10 Wells St & Elm St              855

``` r
top_start %>%
  ggplot(aes(x = reorder(start_station_name, n), y = n)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Top 10 Start Stations (January 2024)",
    x = "Start Station",
    y = "Number of Rides"
  ) +
  theme_minimal()
```

![](final_files/figure-gfm/top-start-stations-plot-1.png)<!-- -->

## Overall summary

    ## Total cleaned rides: 110910

    ## Average trip duration: 12.31 minutes

    ## Average trip distance: 1.07 miles

``` r
write_csv(divvy_clean, "divvy_cleaned_jan2024.csv")
```
