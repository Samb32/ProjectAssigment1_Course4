filepath <- "C:/Users/samuel.baird/OneDrive - Cardinal Health/Documents/R Programming/Summit Data/Survey_Data/activity.csv"

library(data.table)

dt <- fread(file = filepath)

dt <- dt[!is.na(steps),] 

steps_day <- dt[, .(steps_day = sum(steps)), keyby= date]

library(ggplot2) 

hist(x = steps_day)
ggplot(data = steps_day, 
       mapping = aes(x = steps_day) 
) +
  geom_histogram(, 
                 color = "black", 
                 fill = "steelblue" 
  ) +
  labs(title = "Histogram of Steps Taken per Day", 
       x = "Steps per Day", 
       y = "Frequency" 
  ) +
  theme_minimal() 

mean_steps_day <- steps_day[, mean(steps_day, na.rm = TRUE)] #10766.19
print(mean_steps_day)
median_steps_day <- steps_day[, median(steps_day, na.rm = TRUE)] #10765  
print(median_steps_day)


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

mean_steps_intervals <- dt[, mean(steps), interval] 
print(mean_steps_intervals)
max_mean_steps_intervals <- mean_steps_intervals[which.max(V1)]
print(max_mean_steps_intervals) #835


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
