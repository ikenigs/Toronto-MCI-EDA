# Reset environment
#rm(list = ls())

## load required packages
library(tidyverse)
library(dplyr)
library(janitor)
library(ggplot2)
library(fmsb)
library(lubridate)
library(ggrepel)
library(grid)

## read the dataset from csv and do quick peeks 
mci <- read.csv('major-crime-indicators.csv')
mci
glimpse(mci)
summary(mci)

## standardize column names to for consistency
mci <- mci %>% janitor::clean_names()
summary(mci)

## check for missing values across all columns
colSums(is.na(mci))

## inspect rows that contain any missing values to see patterns
mci %>% filter(if_any(everything(), is.na))

## compute percentage of missing values overall to assess impact
colSums(is.na(mci)) / nrow(mci) * 100

## check missing values by year to see if NAs cluster in specific years
## as they are randomly scattered across years, I can safely drop them
mci %>%
  mutate(missing_long = is.na(long_wgs84)) %>%
  group_by(report_year) %>%
  summarize(
    n = n(),
    missing = sum(missing_long),
    pct_missing = 100 * mean(missing_long)
  ) %>%
  arrange(desc(pct_missing))

## remove rows with any missing values 
mci_clean <- mci %>% drop_na()

## filter out rows where occ_year is the string "None", keep only valid years
mci_clean <- mci_clean %>%
  filter(occ_year != "None")

## keep only occurrences from 2014 to 2024 
## we are using year of occurrence; we don't care about report_year
mci_clean <- mci_clean %>%
  filter(occ_year >= 2014 & occ_year <= 2024)

## ensure occ_year is numeric to allow numeric filtering/plotting
## then safely convert to numeric
mci_clean <- mci_clean %>%
  mutate(occ_year = as.numeric(occ_year))

## drop report columns to avoid duplication and keep occurrence-centric fields
## keep only occurrence date fields (removed duplicates in the list)
mci_clean <- mci_clean %>%
  select(-report_year, -report_date, -report_day, -report_dow, -report_doy, -report_hour, -report_month)
summary(mci_clean)

## convert occurrence date string to Date 
mci_clean <- mci_clean %>%
  mutate(occ_date = ymd(occ_date))
mci_clean %>% select(occ_date)

## check unique/distinct value counts per column 
sapply(mci_clean, n_distinct)

## note on data grain / duplication of event ids across mci categories
## this data is provided at the offence and/or victim level,
## therefore one occurrence number may have several rows of data associated to the various MCIs used to categorize the occurrence.

## explore numeric variables quickly
mci_clean %>% 
  select(where(is.numeric)) %>% 
  summary()

## visualize distribution of hour-of-occurrence 
## histogram of occ_hour (24 bins)
mci_clean %>% 
  ggplot(aes(x = occ_hour)) +
  geom_histogram(bins = 24)

## confirm current structure after cleaning
glimpse(mci_clean)

## explore categorical variables: count distinct levels per character column
mci_clean %>%
  summarise(across(where(is.character), n_distinct))

## bar charts for key categorical drivers (premises_type and mci_category)
## we'll use premises_type, mci_category to understand how offences occur
mci_clean %>% 
  ggplot(aes(x = premises_type)) +
  geom_bar() +
  coord_flip()

mci_clean %>% 
  ggplot(aes(x = mci_category)) +
  geom_bar() +
  coord_flip()

## quick frequency table for location_type (sorted)
mci %>% count(location_type, sort = TRUE)

## total number of unique events (overall)
total_unique_events <- mci_clean %>%
  summarise(total_events = n_distinct(event_unique_id))
print(total_unique_events)

## average unique events per month across all years
avg_events_per_month <- mci_clean %>%
  mutate(month = floor_date(occ_date, "month")) %>%       ## round dates to month
  group_by(month) %>%
  summarise(monthly_events = n_distinct(event_unique_id)) %>%
  summarise(avg_monthly_events = mean(monthly_events))
print(avg_events_per_month)

## aggregate unique events by year to study long-term trend (scaled /100)
## count distinct event_unique_id per year
yearly_unique_events <- mci_clean %>%
  group_by(occ_year) %>%
  summarise(n_events = n_distinct(event_unique_id)/100) %>%
  arrange(occ_year)

## view the yearly table 
print(yearly_unique_events, n = Inf)

## plot yearly trend with linear fit and inline labels (000s marker)
ggplot(yearly_unique_events, aes(x = occ_year, y = n_events)) +
  geom_line(size = 1.2) +                               ## thicker main line
  geom_point(size = 2) +                                ## dots on each year
  geom_smooth(method = "lm", se = FALSE,                ## dashed linear trend
              linetype = "dashed", size = 1) +
  geom_label(
    aes(label = round(n_events, 0)),                    ## add label text
    fill = "black",                                     ## background color
    color = "white",                                    ## text color
    fontface = "bold",                                  ## bold text
    size = 3.5,                                         ## text size
    label.padding = unit(0.2, "lines"),                 ## padding inside label
    label.size = 0                                      ## no border line
  ) +
  labs(
    title = "Trend of Unique Crime Events (000s) in Toronto by Year (2014–2024)",
    x = "Year",
    y = "Number of Unique Events"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5)              ## centered title
  )

## extract month and year for seasonality analysis 
mci_clean_monthly <- mci_clean %>%
  mutate(
    year = year(occ_date),
    month = month(occ_date, label = TRUE, abbr = TRUE)  ## Jan, Feb, ..., Dec
  )

## calculate year-over-year growth rate of unique events
yearly_growth <- yearly_unique_events %>%
  mutate(growth_rate = (n_events - lag(n_events)) / lag(n_events) * 100)
print(yearly_growth)

## average unique crime events per year
avg_events_per_year <- yearly_unique_events %>%
  summarise(avg_yearly_events = mean(n_events))
print(avg_events_per_year)

## compute average unique events by month across years (seasonal profile)
monthly_avg <- mci_clean %>%
  mutate(month = month(occ_date, label = TRUE, abbr = TRUE),
         year = year(occ_date)) %>%
  group_by(year, month) %>%
  summarise(n_events = n_distinct(event_unique_id)) %>%
  ungroup() %>%
  group_by(month) %>%
  summarise(avg_events = mean(n_events))

## plot average monthly events (seasonality at-a-glance)
ggplot(monthly_avg, aes(x = month, y = avg_events)) +
  geom_col(fill = "steelblue") +
  labs(
    title = "Average Unique Crime Events by Month ",
    x = "Month",
    y = "Average Monthly Events"
  ) +
  theme_minimal()

## normalize monthly counts within each year to compare seasonal shapes
## extract month/year -> count -> normalize to % of yearly total
monthly_norm <- mci_clean %>%
  mutate(
    year = year(occ_date),
    month = month(occ_date, label = TRUE, abbr = TRUE)
  ) %>%
  group_by(year, month) %>%
  summarise(n_events = n_distinct(event_unique_id), .groups = "drop") %>%
  group_by(year) %>%
  mutate(
    pct_of_year = n_events / sum(n_events)               ## normalize within year
  ) %>%
  ungroup()

## line plot of normalized monthly shares per year + average seasonal line
ggplot(monthly_norm, aes(x = month, y = pct_of_year, group = year, color = factor(year))) +
  geom_line(alpha = 0.6) +
  stat_summary(aes(group = 1), fun = mean, geom = "line", color = "black", size = 1.2) +  ## average trend line
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Seasonality in Crime Events",
    x = "Month",
    y = "Share of Yearly Crime",
    color = "Year"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5)              ## centered title
  )

## heatmap of normalized monthly shares by year (calendar-like view)
ggplot(monthly_norm, aes(x = month, y = factor(year), fill = pct_of_year)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "red", labels = scales::percent_format(accuracy = 1)) +
  labs(
    title = "Heatmap of Monthly Share of Crime by Year",
    x = "Month",
    y = "Year",
    fill = "% of Yearly Total"
  ) +
  theme_minimal()

## aggregate by day-of-week and hour for weekly daily pattern heatmap
day_hour_heatmap_data <- mci_clean %>%
  mutate(
    occ_dow = trimws(occ_dow),  ## remove trailing spaces like "Wednesday "
    occ_dow = factor(occ_dow, 
                     levels = c("Monday", "Tuesday", "Wednesday", 
                                "Thursday", "Friday", "Saturday", "Sunday"),
                     ordered = TRUE)
  ) %>%
  group_by(occ_dow, occ_hour) %>%
  summarise(n_events = n_distinct(event_unique_id), .groups = "drop")

## heatmap of unique events by day-of-week vs hour (temporal hotspots)
ggplot(day_hour_heatmap_data, aes(x = occ_hour, y = occ_dow, fill = n_events)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "white", high = "red") +
  scale_x_continuous(breaks = seq(0, 23, by = 2)) +      ## tick every 2 hours
  labs(
    title = "Heatmap of Unique Crime Events by Day and Hour",
    x = "Hour of Day",
    y = "Day of Week",
    fill = "Event Count"
  ) +
  theme_minimal()

## compute total unique events by neighbourhood (overall ranking)
neighbourhood_crime <- mci_clean %>%
  group_by(neighbourhood_140) %>%
  summarise(n_events = n_distinct(event_unique_id)) %>%
  arrange(desc(n_events))

## identify top 10 neighbourhoods by total events (vector of names)
top10_neighbourhoods <- neighbourhood_crime %>%
  slice_max(n_events, n = 10)

## plot top 10 neighbourhoods (bars, descending, flipped for readability)
ggplot(top10_neighbourhoods, aes(x = reorder(neighbourhood_140, n_events), y = n_events)) +
  geom_col(fill = "tomato") +
  coord_flip() +
  labs(
    title = "Top 10 Toronto Neighbourhoods by Crime Events",
    x = "Neighbourhood",
    y = "Number of Unique Events"
  ) +
  theme_minimal()

## compute crime composition by neighbourhood and mci category
crime_by_type <- mci_clean %>%
  group_by(neighbourhood_140, mci_category) %>%
  summarise(n_events = n_distinct(event_unique_id)) %>%
  ungroup()

## keep only previously identified top neighbourhoods for faceting (top 10)
top_neigh <- top10_neighbourhoods$neighbourhood_140

crime_by_type_top <- crime_by_type %>%
  filter(neighbourhood_140 %in% top_neigh)

## facet bar charts showing category mix within each top neighbourhood (top 10)
ggplot(crime_by_type_top, aes(x = mci_category, y = n_events, fill = mci_category)) +
  geom_col() +
  facet_wrap(~ neighbourhood_140, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Crime Type Distribution in Top Neighbourhoods",
    x = "Major Crime Category",
    y = "Number of Unique Events"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

## find the top neighbourhood for each crime category (winner-takes-all)
top_neighbourhood_by_crime_type <- mci_clean %>%
  group_by(mci_category, neighbourhood_140) %>%
  summarise(n_events = n_distinct(event_unique_id), .groups = "drop") %>%
  group_by(mci_category) %>%
  slice_max(n_events, n = 1, with_ties = FALSE) %>%
  arrange(desc(n_events))
print(top_neighbourhood_by_crime_type)

## recompute top 10 neighbourhoods (kept as in original for redundancy)
top10_neighbourhoods <- mci_clean %>%
  group_by(neighbourhood_140) %>%
  summarise(n_events = n_distinct(event_unique_id), .groups = "drop") %>%
  arrange(desc(n_events)) %>%
  slice_head(n = 10)

## final top-10 neighbourhoods chart (darkred theme)
ggplot(top10_neighbourhoods, aes(x = reorder(neighbourhood_140, n_events), y = n_events)) +
  geom_col(fill = "darkred") +
  coord_flip() +
  labs(
    title = "Top 10 Neighbourhoods by Total Crime Events",
    x = "Neighbourhood",
    y = "Number of Unique Events"
  ) +
  theme_minimal()

## compute top 5 neighbourhoods by total events (new plot)
top5_neighbourhoods <- neighbourhood_crime %>%
  slice_max(n_events, n = 5)

## filter crime data for top 5 neighbourhoods
crime_by_type_top5 <- crime_by_type %>%
  filter(neighbourhood_140 %in% top5_neighbourhoods$neighbourhood_140)

## facet bar charts showing category mix within each of the top 5 neighbourhoods (new plot)
ggplot(crime_by_type_top5, aes(x = mci_category, y = n_events, fill = mci_category)) +
  geom_col() +
  facet_wrap(~ neighbourhood_140, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Crime Type Distribution in Top 5 Neighbourhoods",
    x = "Major Crime Category",
    y = "Number of Unique Events"
  ) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  theme(
    plot.title = element_text(hjust = 0.5)              ## centered title
  )

