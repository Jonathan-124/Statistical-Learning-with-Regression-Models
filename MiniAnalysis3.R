setwd("~/Documents/Gothenburg University/Courses/MSG501 - Statistical Learning with Regression Models/Mini-Analyses/#3")

library(chron)
library(vioplot)  
library(dplyr)
library(car)
library(ISLR2)

# Reading in the data
bikesharing <- read.csv("bikesharing.csv", header=TRUE)
bikesharing <- data.frame(bikesharing)

# Extracting data from bikesharing$timestamp
bikesharing$timestamp <- as.chron(bikesharing$timestamp)
bikesharing$hrs<-hours(bikesharing$timestamp) 
bikesharing$mnths<-months(bikesharing$timestamp)
bikesharing$date <- dates(bikesharing$timestamp) 

# Creating new time_of_day categorical variable in bikesharing dataframe
bikesharing$time_of_day <- case_when(
  ((bikesharing$hrs>=6)&(bikesharing$hrs<=9)) ~ "morning",
  ((bikesharing$hrs>=10)&(bikesharing$hrs<=15)) ~ "lunchtime",
  ((bikesharing$hrs>=16)&(bikesharing$hrs<=19)) ~ "evening",
  TRUE ~ "night" #((bikes$hour>=20)|(bikes$hour<=05)) ~ "night"
)

# Creating new "is_workday" and "is_rush_hour" binary variables in bikesharing dataframe
bikesharing$is_workday <- as.integer(!as.logical(bikesharing$is_weekend))*(!as.logical(bikesharing$is_holiday))
bikesharing$is_rush_hour <- as.integer( bikesharing$is_workday == 1 & ( (bikesharing$hrs>=6 & bikesharing$hrs<=9) | (bikesharing$hrs>=16 & bikesharing$hrs<=19) ) )

# Marking the days where tube-strikes occurred
bikesharing$is_tubestrike <- 0
bikesharing[bikesharing$date==chron(dates="07/09/15") | bikesharing$date==chron(dates="08/06/15"), ]$is_tubestrike <- 1

# Refactoring labels for most categorical variables
bikesharing$weather_code <-factor(bikesharing$weather_code,levels=c("1","2","3","4","7","10", "26", "94"),labels=c("Clear","Few Clouds","Broken Clouds","Cloudy","Rain", "Rain with Thunderstorm", "Snowfall", "Freezing Fog"))
bikesharing$season <-factor(bikesharing$season,levels=c("0", "1", "2", "3"),labels=c("Spring", "Summer", "Fall", "Winter"))
bikesharing$time_of_day <- factor(bikesharing$time_of_day, levels = c("morning", "lunchtime", "evening", "night"))
bikesharing$is_workday <- factor(bikesharing$is_workday, levels = c(0, 1), labels = c("not workday", "workday"))
bikesharing$is_holiday <- factor(bikesharing$is_holiday, levels = c(0, 1), labels = c("not holiday", "holiday"))
bikesharing$is_rush_hour <- factor(bikesharing$is_rush_hour, levels = c(0, 1), labels = c("not rush hour", "rush hour"))

# Defining function for aggregating data per day
summarize_daily = function(df) {
  df %>%
    group_by(date) %>%
    summarise(
      cnt = sum(cnt),
      t1 = mean(t1),
      t2 = mean(t2),
      hum = mean(hum),
      wind_speed = mean(wind_speed),
      is_workday = first(is_workday),
      is_weekend = first(is_weekend),
      is_holiday = first(is_holiday),
      season = first(season),
      mnths = first(mnths),
      is_tubestrike = first(is_tubestrike)
    )
}

# Creating daily aggregates for base bikesharing dataframe
bikesharing.daily = summarize_daily(bikesharing)

# Creating new data sets workday_bikesharing (with two tubestrike outliers removed) and restday_bikesharing:
workday_bs <- bikesharing %>% filter(is_workday == "workday" & is_tubestrike == 0)
workday_bs.daily = summarize_daily(workday_bs)

restday_bs <- bikesharing %>% 
              filter(is_workday == "not workday" 
                    & is_tubestrike == 0)
restday_bs.daily = summarize_daily(restday_bs)


################################################
# OWN ANALYSIS
################################################

# TRYING OLSRR Package (without pMSE)
library(olsrr)

model1 = lm(cnt ~ t1 + hum + wind_speed + is_weekend 
            + season, data=restday_bs.daily)

#All subsets regression
out <- ols_step_all_possible(model1)
plot(out)

# New model with t1, hum, wind_speed, but interactions included
model16 = lm(cnt ~ t1 + hum + wind_speed, data=restday_bs.daily)
model16_interac = lm(cnt ~ t1 * hum * wind_speed, data=restday_bs.daily)

anova(model16, model16_interac)

# However, looking at the model summaries...
summary(model16)
summary(model16_interac)
