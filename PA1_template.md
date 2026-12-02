---
title: "Daily Activity Patterns from a Personal Step Monitor"
---

## Loading and preprocessing the data

The dataset records steps in five-minute intervals during Octoberr and November 2012. I read the original data and converted the date column to R's date format. I also converted the interval codes to minutes starting midnight so that the time plots show equal spacing between five-minute intervals.


```r
knitr::opts_chunk$set(echo = TRUE, fig.path = "figure/",
                      fig.width = 8, fig.height = 4.5)

if (file.exists("activity.csv")) {
  activity <- read.csv("activity.csv")
} else {
  if (!file.exists("activity.zip")) {
    download.file(
      "https://d396qusza40orc.cloudfront.net/repdata%2Fdata%2Factivity.zip",
      "activity.zip", mode = "wb"
    )
  }
  activity <- read.csv(unz("activity.zip", "activity.csv"))
}

activity$date <- as.Date(activity$date)
activity$minute <- (activity$interval %/% 100) * 60 +
  activity$interval %% 100
```

## What is the mean total number of steps taken per day?

Before totalling the steps for each date, I eliminated any missing step measurements. As a result, dates without measurements are not included in the daily total. Zeros that are recorded are retained.


```r
observed <- activity[!is.na(activity$steps), ]
daily_observed <- aggregate(steps ~ date, data = observed, FUN = sum)
mean_observed <- mean(daily_observed$steps)
median_observed <- median(daily_observed$steps)

# Use the same bin edges in both histograms.
daily_breaks <- seq(
  0, max(2500, ceiling(max(daily_observed$steps) / 2500) * 2500),
  by = 2500
)

hist(daily_observed$steps, breaks = daily_breaks,
     main = "Daily step totals before imputation",
     xlab = "Total steps per day", ylab = "Number of days",
     col = "steelblue")
```

![plot of chunk observed-totals](figure/observed-totals-1.png)

The mean was **1.076619 &times; 10<sup>4</sup> steps per day**, and the median was **10765 steps per day**.

## What is the average daily activity pattern?

I averaged the observed step counts for each five-minute interval through the dates.


```r
interval_means <- aggregate(
  steps ~ interval + minute, data = observed, FUN = mean
)
interval_means <- interval_means[order(interval_means$minute), ]
peak <- interval_means[which.max(interval_means$steps), ]

plot(interval_means$minute, interval_means$steps, type = "l",
     xaxt = "n", xlab = "Time of day",
     ylab = "Mean steps per five minutes",
     main = "Average daily activity pattern", col = "steelblue")
axis(1, at = seq(0, 1440, by = 240),
     labels = c("00:00", "04:00", "08:00", "12:00",
                "16:00", "20:00", "24:00"))
```

![plot of chunk average-pattern](figure/average-pattern-1.png)

The interval with the highest mean was **08:35** (interval code **835**), with **206.17 steps** on average.

## Imputing missing values

I substituted the mean for the same five-minute interval across days with observations for each missing step count. This gives approximate for dates without measurements while keeping the usual time-of-day pattern. I saved the compleeted data in a another dataset and kept all observed values.


```r
missing <- is.na(activity$steps)
missing_count <- sum(missing)

activity_filled <- activity
activity_filled$steps[missing] <- interval_means$steps[
  match(activity$interval[missing], interval_means$interval)
]
stopifnot(!anyNA(activity_filled$steps))

daily_filled <- aggregate(steps ~ date, data = activity_filled, FUN = sum)
mean_filled <- mean(daily_filled$steps)
median_filled <- median(daily_filled$steps)
```

There were **2304 missing step counts**. The number of dates with a daily total increased from **53** to **61** after imputation.


```r
filled_breaks <- seq(
  0, max(tail(daily_breaks, 1),
         ceiling(max(daily_filled$steps) / 2500) * 2500),
  by = 2500
)

hist(daily_filled$steps, breaks = filled_breaks,
     main = "Daily step totals after imputation",
     xlab = "Total steps per day", ylab = "Number of days",
     col = "seagreen4")
```

![plot of chunk imputed-totals](figure/imputed-totals-1.png)

| Measure | Before imputation | After imputation | Change |
|---|---:|---:|---:|
| Mean daily steps | 1.076619 &times; 10<sup>4</sup> | 1.076619 &times; 10<sup>4</sup> | 0 |
| Median daily steps | 1.0765 &times; 10<sup>4</sup> | 1.076619 &times; 10<sup>4</sup> | 1.19 |

The mean stayed the same. The mediaan moved toward the mean because the new included dates were assigned totals based on typical activity at each time of day. This concentrates estimated daily totals near the center of thee distribution.

## Are activity patterns different on weekdays and weekends?

I categorised each day as a weekday or a weekend using the completed dataset. To enable a direct comparison of respective activity levels, both panels have the same vertical scale.


```r
day_number <- as.POSIXlt(activity_filled$date)$wday
activity_filled$day_type <- factor(
  ifelse(day_number %in% c(0, 6), "weekend", "weekday"),
  levels = c("weekday", "weekend")
)

by_day_type <- aggregate(
  steps ~ minute + day_type, data = activity_filled, FUN = mean
)
by_day_type <- by_day_type[order(by_day_type$minute), ]
shared_ylim <- c(0, max(by_day_type$steps))

old_par <- par(mfrow = c(2, 1), mar = c(4, 5, 2, 1))
for (day in levels(activity_filled$day_type)) {
  panel <- by_day_type[by_day_type$day_type == day, ]
  plot(panel$minute, panel$steps, type = "l", ylim = shared_ylim,
       xaxt = "n", xlab = "Time of day",
       ylab = "Mean steps per five minutes",
       main = if (day == "weekday") "Weekdays" else "Weekends",
       col = "steelblue")
  axis(1, at = seq(0, 1440, by = 240),
       labels = c("00:00", "04:00", "08:00", "12:00",
                  "16:00", "20:00", "24:00"))
}
```

![plot of chunk weekday-weekend](figure/weekday-weekend-1.png)

```r
par(old_par)
```

The weekday panel shows a sharper morning peak, while weekend activity is spread more broadly across the day. These patterns describe the person in this dataset.
