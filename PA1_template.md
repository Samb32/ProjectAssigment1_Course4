# PA1_template

Author: Samuel Baird

## Loading in the Dataset

Let's first load in the data by creating a filepath object, loading the data.table package, and finally creating the data.table object (dt) using the fread function of the data.table package on the filepath object.

``` r
filepath <- "repdata_data_activity/activity.csv"

library(data.table)

dt <- fread(file = filepath)
```


## Creating a Histogram of Steps Per Day

1. First, we remove all NA values from the dt. 

2. Then we create a new data object thaet includes the sum of steps per day.

3. Then, we load in the ggplot package to plot the histogram.

4. lastly, we plot the histogram of steps per day using the ggplot package.

``` r
dt <- dt[!is.na(steps),] 

steps_day <- dt[, .(steps_day = sum(steps)), keyby= date]

library(ggplot2) 
```

```
## Need help? Try Stackoverflow:
## https://stackoverflow.com/tags/ggplot2
```

``` r
ggplot(data = steps_day, 
       mapping = aes(x = steps_day) 
       ) +
  geom_histogram(
                   color = "black", 
                 fill = "steelblue" 
                 ) +
  labs(title = "Histogram of Steps Taken per Day", 
       x = "Steps per Day", 
       y = "Frequency" 
       ) +
  theme_minimal() 
```

```
## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![plot of chunk unnamed-chunk-2](figure/unnamed-chunk-2-1.png)

## Mean and Median Steps per Day

To determine the mean and median step per day, we first create an object (mean_steps_day) that include the mean steps by each day in the steps_day data table. We then print the object to ensure we have correctly identified the mean steps by each day. 

Next, we do the same thing but now to determine the median steps per day in the median_steps_day object.

``` r
mean_steps_day <- steps_day[, mean(steps_day, na.rm = TRUE)] #10766.19
print(mean_steps_day)
```

```
## [1] 10766.19
```

``` r
median_steps_day <- steps_day[, median(steps_day, na.rm = TRUE)] #10765  
print(median_steps_day)
```

```
## [1] 10765
```

## Time Series Plot:Average Steps Taken Per Day

To determine the average steps taken per interval, we'll do the following...

1. First, create a data.table object that contains the average steps taken per interval.

2. Then, for interpretibility, we'll change the V1 column in the object mean_steps_interval to "steps". 

3. Now we will plot the object mean_steps_inteval with the x-axis as the interval and the y-axis as the steps taken by interval. This will use geom_line and geom_point so that we can see each day and the fluctuation in the mean steps taken throughout the length of the time period provided in the data. 


``` r
mean_steps_intervals <- dt[, mean(steps, na.rm = TRUE), interval]

setnames(x = mean_steps_intervals, old = "V1", new = "steps")

ggplot(data = mean_steps_intervals, 
       mapping = aes(x = interval, 
                     y = steps) 
) +
  geom_line() + 
  geom_point() +  
  labs(title = "Daily Average Steps", 
       x = "Date",
       y = "Average Steps"
  ) +
  theme_minimal() 
```

![plot of chunk unnamed-chunk-4](figure/unnamed-chunk-4-1.png)

## 5-min int mean max steps

1. To determine the max mean steps taken by every 5-minute interval, we will first create an object (mean_steps_intervals) that includes the mean steps by every interval. 

2. Then, we will determine which row in this object contains the maximum mean steps using the which.max function and creating an object that contains the information for the interval and value of the max mean interval.

3. Interval 835 has the average maximum steps taken during a 5-minute interval of 206.1698

``` r
mean_steps_intervals <- dt[, mean(steps), interval] 
print(mean_steps_intervals)
```

```
##      interval        V1
##         <int>     <num>
##   1:        0 1.7169811
##   2:        5 0.3396226
##   3:       10 0.1320755
##   4:       15 0.1509434
##   5:       20 0.0754717
##  ---                   
## 284:     2335 4.6981132
## 285:     2340 3.3018868
## 286:     2345 0.6415094
## 287:     2350 0.2264151
## 288:     2355 1.0754717
```

``` r
max_mean_steps_intervals <- mean_steps_intervals[which.max(V1)]
print(max_mean_steps_intervals) #835
```

```
##    interval       V1
##       <int>    <num>
## 1:      835 206.1698
```

## Histogram of Steps with Imputation

To impute the data, we will first...

1. Create a new data.table object (dt2) that includes all NA values. 

2. We then inspect dt2 to determine which columns have NA values. 

3.Now, we will impute every missing value in the column steps, with the mean of steps determined without NA values. 

4. Finally, we will plot the entire dataset with the included missing values imputed by the step mean. 


``` r
dt2 <- fread(input = filepath)

is.na(dt2) 
dt2[, class(steps)] 

imputed_data <- dt[, impute_steps := ifelse(is.na(steps), yes = mean(steps, na.rm = TRUE), steps)] 

imputed_data[is.na(impute_steps), .N]

steps_day_imputed <- imputed_data[, .(impute_steps = sum(impute_steps)), keyby= date]

ggplot(data = steps_day_imputed, mapping = aes(x = impute_steps)) +
  geom_histogram(colour = "black", 
                 fill = "steelblue") +
  labs(title = "Histogram of Steps per day with Imputed Data",
       x = "Steps per day",
       y = "Frequency") +
  theme_minimal()
```

```
## `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![plot of chunk unnamed-chunk-6](figure/unnamed-chunk-6-1.png)

## Average Steps by Weekend/Weekday


To plot the average steps by weekend or weekday, we...

1. First create a new variable "Weekdays" using the weekdays function and apply it to the variable date in our data table.

2. Next, we create a "Weekend" variable that is everything in the "Weekday" variable that only includes "Saturday" or "Sunday".

3. We can now plot both the average steps for the Weekdays and Weekend days by using the facet_wrap function in ggplot. 

``` r
dt2[, Weekdays := weekdays(date)]

dt2[, Weekends := ifelse(Weekdays %in% c("Saturday", "Sunday"), 
                         yes = "Weekend", 
                         no = "Weekday")]

ggplot(data = dt2, mapping = aes(x = interval, 
                                 y = steps)) +
         stat_summary(fun = mean, 
                      geom = "point") +
         stat_summary(fun = mean, 
                      geom = "line") + 
         theme_minimal() +
  facet_wrap(~Weekends) + 
  labs(title = "Average Steps by Weekend or Weekday", 
       x = "5-Minute Intervals",
       y = "Average Steps per Day")
```

```
## Warning: Removed 2304 rows containing non-finite outside the scale range
## (`stat_summary()`).
## Removed 2304 rows containing non-finite outside the scale range
## (`stat_summary()`).
```

![plot of chunk unnamed-chunk-7](figure/unnamed-chunk-7-1.png)
