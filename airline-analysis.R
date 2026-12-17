##RESEARCH METHODS ANALYTICS PROJECT
##AIRLINE DELAY DATA 
##RESEARCH QUESTION: 
##10/20/26

##PHASE ZERO: LOAD DATA AND LIBRARIES ------
rm(list = ls())

library(tidyverse)
library(readr)
library(dplyr)
library(ggplot2)
library(caret)
library(pROC)
library(broom)
#install.packages("car")
library(car)

airline_r <- read.csv("~/Desktop/T_ONTIME_REPORTING-2.csv")
#544003 observations with 40 variables 

##PHASE ONE: INSPECT AND CLEAN ------
#lets inspect data first before cleaning
table(airline_r$ARR_DEL15, useNA = "ifany")
#our DV for this project
#409757 flights arrived less than 15 min late
#107745 arrived 15 or more min late
#26781 missing
table(airline_r$DAY_OF_WEEK, useNA = "ifany")
table(airline_r$CRS_DEP_TIME)
table(airline_r$DEP_TIME_BLK, useNA = "ifany")
#probs will use for log regress
table(airline_r$CANCELLED, useNA = "ifany")
#25635 were cancelled 
table(airline_r$DIVERTED, useNA = "ifany")
#1146 were diverted
#that total matches the 26781 missing for arrdel15
#lets look at missingness 
missing_count <- colSums(is.na(airline_r))
missing_count
#lets turn to percentage
missing_percent <- colMeans(is.na(airline_r)) * 100
missing_percent
#okay not bad, IV has no missing and Dv has a bit
#will say the delay cause ones have a lot though
#lets look at some missingness tables to evaluate further
table(airline_r$CANCELLED, is.na(airline_r$ARR_DEL15))
table(airline_r$DIVERTED, is.na(airline_r$ARR_DEL15))
#was correct earlier that the missingness is from these
#okay going to start cleaning officially now
#lets select variables that are relevant to our project
airline_clean <- airline_r %>%
  dplyr::select(FL_DATE, DAY_OF_WEEK, OP_UNIQUE_CARRIER, ORIGIN, DEST, CRS_DEP_TIME, DEP_TIME_BLK, CRS_ARR_TIME, DEP_DELAY, ARR_DELAY, ARR_DEL15, CANCELLED, DIVERTED, DISTANCE)
#down to 14 variables now 
#shall we filter cancelled and diverted or just remove
#i say filter to start, then maybe remove idk
airline_clean <- airline_clean %>%
  filter(
    CANCELLED == 0,
    DIVERTED == 0,
    !is.na(ARR_DEL15)
  )
#dropped to 517,222 observations
#lets verify everything worked within this
colSums(is.na(airline_clean))
#safe here
round(prop.table(table(airline_clean$ARR_DEL15)) * 100, 2)
#79.22% are not 15 min late
#20.78% are 15+ min late
#okay so everything went smooooooth 
#moving forward

##PHASE TWO: VARIABLE CODING -----
#looking through variables, i want dayofweek to actually be categorical with actual days as the variables and not a 1-7 system
#lets recode
airline_clean <- airline_clean %>%
  mutate(
    DAY_NAME = factor(DAY_OF_WEEK, levels = 1:7, labels = c(
      "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"
    ))
  )
table(airline_clean$DAY_OF_WEEK, airline_clean$DAY_NAME)
#okay worked well 
#next idea is to change deptimeblk into categorical as well
#lets look at the entirety of the time blocks
table(airline_clean$DEP_TIME_BLK)
#there are 19 time blocks 
airline_clean <- airline_clean %>% 
  mutate(
    TIME_BLK = factor(DEP_TIME_BLK, levels = c(
      "0001-0559", "0600-0659", "0700-0759", "0800-0859", "0900-0959", "1000-1059", "1100-1159", "1200-1259", "1300-1359", "1400-1459", "1500-1559", "1600-1659", "1700-1759", "1800-1859", "1900-1959","2000-2059", "2100-2159", "2200-2259", "2300-2359"
    ))
  )
table(airline_clean$DEP_TIME_BLK, airline_clean$TIME_BLK)
#think we are done here, time for descriptive

##PHASE THREE: DESCRIPTIVE STATISTICS -----
#to start, lets look at day of week with arrdel15
table(airline_clean$DAY_NAME, airline_clean$ARR_DEL15)
#okay lets lowkey create a percentage for each day, will be easier to look at
round(prop.table(table(airline_clean$DAY_NAME, airline_clean$ARR_DEL15), margin = 1) * 100, 2)
#monday 75.52% are not 15 min late
#tuesday 84.22% are not 15 min late
#wednesday 84.7% are not 15 min late
#thursday 80.82% are not 15 min late
#friday 79.66% are not 15 min late
#saturday 77.47% are not 15 min late
#sunday 72.08% are not 15 min late, worst day of the week with timing 
#now lets look at the same with time blk
round(prop.table(table(airline_clean$TIME_BLK, airline_clean$ARR_DEL15), margin = 1) * 100, 2)
#not going to write all of these out but  worst performing time slot is 1900-1959 and best performing is 0001-0559 (as expected)
#lets combine these into one table
delays_table <- table(airline_clean$TIME_BLK, airline_clean$DAY_NAME, airline_clean$ARR_DEL15)
delays_table
delay_p <- prop.table(delays_table, margin = c(1, 2)) * 100
delay_p
#almost 40% of flights on sundays from 7-8pm were at least 15 min late
#big pattern difference when you compare same time with diff days like wednesday having 17.56%
#seems like delays grow as day goes on 

##PHASE FOUR: LOGISTIC REGRESSION ----
#using log because arrdel is binary 
#lets do a few models to evaluate results
#first model examining relationship between scheduled dep time, day of week, and likelihood of 15+ min late
log1 <- glm(
  ARR_DEL15 ~ TIME_BLK + DAY_NAME,
  data = airline_clean,
  family = binomial
)
summary(log1)
#lets add odd ratio then interpret
round(exp(coef(log1)), 3)
#complete statistical significance p <.001
#as before, coefs increase as time goes on before going down at later times
#sunday has highest odds of 15+ min late
#wednesday had lowest odds 
#for the odd ratios, theres big jumps
#1200-1959 are all above 100% going up to 179% higher odds 
#1900 block was worst one, flights had 2.8 higher odds to be late compared to 0001 block
#overall results suggest that both variables are associated with arrival times

#model two 
#going to see if same relationship DIFFERS by weekday
log2 <- glm(
  ARR_DEL15 ~ TIME_BLK * DAY_NAME,
  data = airline_clean,
  family = binomial
)
summary(log2)
#lets add odd ratio then interpret
round(exp(coef(log2)), 3)
#all departure time coefs are positive and statistically significant 
#later departure times have higher odds of 15+ min delays on mondays
#friday-sunday has stronger associations during later times
#sunday evening flights are strong with delays
#for odds ratios, 1900 block tends to have x the odds for most days compared to 001 block
#gave more reasoning for sunday being most delayed day 

#now lets do the model comparison
#going to use anova
anova(log1, log2, test = "Chisq")
#log 2 had lower residual deviance
#the model though was statistically significant
#log 2 > log 1
AIC(log1, log2)
#log 2 has lower aic 
#log 2 had better aic with 108 more parameters, lowkey crazy
#both tests favor log 2

#lets run some other tests just to see some results, may not use we shall see
#lets do another chi sq but with weekday and arrival delay status
chisq1 <- chisq.test(table(airline_clean$DAY_OF_WEEK, airline_clean$ARR_DEL15))
chisq1
#statistically significant 
#weekday and arrival delay status are associated
#supports the results in descpritive statistics and logistic regressions
#i want to test the strength of the association
#going to run cramers v
#have to create a contigency table first
weekday_t <- table(airline_clean$DAY_OF_WEEK, airline_clean$ARR_DEL15)
cramers_v <- sqrt(as.numeric(chisq1$statistic) /
                    (sum(weekday_t) *
                       min(nrow(weekday_t)-1, ncol(weekday_t)-1)))
cramers_v
#went completely against other results lol great
#[1] 0.09836052 = weak association
#so the association is statistically signficant but association is weak

#lets look at delay rates for each day of jan
jan_daily_delays <- airline_clean %>%
  group_by(FL_DATE, DAY_NAME) %>%
  summarise(
    flights = n(),
    delayed = sum(ARR_DEL15 == 1),
    delay_pct = mean(ARR_DEL15 == 1) * 100,
    .groups = "drop"
  )
jan_daily_delays
#gotta get all 31 on screen
print(jan_daily_delays, n = 31)
#okay evaluating it and jan 25 had highest which was a sunday (43.2% delay rate)
#jan 13 tuesday had lowest at 6.67%
#jan 25-28 had very high kdelay rates
#sunday rates varied from 16.3% to 43.2%
#findings cant be generalized, but just interesting to look at
#time for viz i think, will check with group if need more

##PHASE SIX: VISUALIZATIONS -------
#going to create a weekday bar chart probs
#have to create percentages first (like above)
weekday_p <- airline_clean %>%
  group_by(DAY_NAME) %>%
  summarise(
    flights = n(),
    delayed = sum(ARR_DEL15 == 1),
    delay_p = mean(ARR_DEL15 == 1) * 100,
    .groups = "drop"
  )
weekday_p
#time to create plot since it worked 
#want it to pop and be nice to look at 
ggplot(weekday_p, aes(
  x = DAY_NAME,
  y = delay_p,
  fill = DAY_NAME
)) +
geom_col() +
  geom_text(aes(
    label = round(delay_p, 1)),
    vjust = -0.5) + 
  scale_fill_manual(values = c(
    "#355C7D", "#4E89AE", "#69B8B4", "#7BC8A4", "#E9C46A", "#F4A261", "#E76F51"
  )) +
  labs(
    title = "Arrival Delays by Day of the Week",
    subtitle = "January 2026 | Flights arriving 15+ minutes late",
    x = "Day of Week",
    y = "Delayed Flights (%)"
  ) +
  theme_minimal() + 
  theme(legend.position = "none")
 #okay looks interesting , want to change color and label 
#just goign to add above 
#yea looks a lot better 
#lets do the next one 

#want to do a time one
#lets calculate percentages for that 
time_p <- airline_clean %>%
  group_by(TIME_BLK, DAY_NAME) %>%
  summarise(
    delay_p = mean(ARR_DEL15 == 1) * 100,
    .groups = "drop"
  )
time_p
#now time for graph
ggplot(time_p, aes(
  x = TIME_BLK,
  y = delay_p,
  color = DAY_NAME,
  group = DAY_NAME
)) +
  geom_line(linewidth = 1) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c(
    "#355C7D", "#4E89AE", "#69B8B4", "#7BC8A4", "#E9C46A", "#F4A261", "#E76F51"
  )) +
  scale_x_discrete(labels = c(
    "12AM-6AM", "6 AM", "7 AM", "8 AM", "9 AM", "10 AM", "11 AM", "12 PM", "1 PM", "2 PM", "3 PM", "4 PM", "5 PM", "6 PM", "7 PM", "8 PM", "9 PM", "10 PM", "11 PM"
  )) +
  labs(
    title = "How Do Arrival Delays Change Throughout the Day?",
    subtitle = "January 2026 | Flights arriving 15+ minutes late",
    x = "Scheduled Departure Time",
    y = "Delayed Flights (%)",
    color = "Day of Week"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#okay looks great
#next one 

#creating a heatmap for arrival delay
ggplot(time_p, aes(
  x = TIME_BLK,
  y = DAY_NAME,
  fill = delay_p
)) +
  geom_tile(color = "white") +
  scale_fill_gradient(low = "#FDE68A", high = "#DC2626") +
  scale_x_discrete(labels = c(
    "12AM-6AM", "6 AM", "7 AM", "8 AM", "9 AM", "10 AM", "11 AM", "12 PM", "1 PM", "2 PM", "3 PM", "4 PM", "5 PM", "6 PM", "7 PM", "8 PM", "9 PM", "10 PM", "11 PM"
  )) +
  labs(
    title = "When Are Flights Most Likley to Arrive Late?",
    subtitle = "January 2026 | Flights arriving 15+ minutes late",
    x = "Scheduled Departure Time",
    y = "Day of Week",
    fill = "Delay Rate %"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#looks really good after changing colors
#want to create a daily line graph for delays
#have to fix the text for dates before if i want to though
jan_daily_delays$FL_DATE <- as.Date(jan_daily_delays$FL_DATE, format = "%m/%d/%Y %I:%M:%S %p")
#okay lets see
jan_daily_delays <- jan_daily_delays %>%
  arrange(FL_DATE)
jan_daily_delays
#looks good
ggplot(jan_daily_delays, aes(
  x = FL_DATE,
  y = delay_pct
)) +
  geom_line(color = "#2563EB", linewidth = 1.2) +
  geom_point(color = "#14B8A6", size = 2.5) +
  labs(
    title = "How Did Arrival Delays Change Throughout January 2026?",
    subtitle = "U.S. Domestic Flights",
    x = "Date",
    y = "Flights Delayed 15+ Minutes (%)"
  ) +
  theme_minimal()


