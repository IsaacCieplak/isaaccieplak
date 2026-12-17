#COSC 6520 PROJECT TWO
#PEOPLE ANALYTICS: EMPLOYEE SUSTAINABILITY
#Research Question: workforce sustainability over two decades
#how have workplace condtions changed over time? 
#which workplace factors are associated with overwork?
#11/2/2026
#Using a dataset from GSS and their 1972-2024 report

##PHASE ONE: IMPORTS ------
#found a dataset but downlaoded from stata, using haven to import
library(tidyverse)
library(haven)
library(dplyr)
library(tidyr)
library(ggplot2)
library(cluster)
library(caret)
library(rpart)
library(rpart.plot)
library(forecast)

gss_raw <- read_dta("~/Desktop/gss_7224.dta")

##PHASE TWO: SORT AND CLEAN -------
#we are going to only do 2000 and up for this for relevancy
years <- c(2000, 2002, 2004, 2006, 2008, 2010, 2012, 2014, 2016, 2018, 2021, 2022, 2024)
gss_raw <- gss_raw %>%
  filter(year %in% years)
#dropped down to 37583 observations thankfully 
#have to filter for variables now
gss_raw %>%
  count(year)
#just wanted to see how many per year 
#i went through all variables online, tried to download orignally from variables selected so im going to double check if my variables are included in here
variables <- c("year", "wrkstat", "hrs2", "age", "race", "sex", "rincome", "trust",
               "satjob1", "jobsec", "jobpromo", "jobmeans", "wksup", "wrktype", "yearsjob",
               "wrksched", "moredays", "mustwork", "chngtme", "wrkhome", "famwkoff",
               "secondwk", "learnnew", "workfast", "overwork", "respect", "trustman",
               "safetywk", "proudemp", "prodctiv", "wksmooth", "partteam", "wkdecide",
               "toofewwk", "promteok", "hlpequip", "haveinfo", "wkfreedm", "fringeok",
               "supcares", "condemnd", "promtefr", "jobsecok", "suphelp", "wrktime", "cowrkhlp",
               "manvsemp", "wkpraise", "trynewjb", "spvtrfair", "stress")
check <- data.frame(
  variable = variables,
  exists = variables %in% names(gss_raw)
)
check %>%
  filter(exists == FALSE)
#worked
gss_2 <- gss_raw %>%
  select(all_of(variables))
#down to 51 variables 
#going to see availability of variable per year to see which ones to work with 
availability <- gss_2 %>%
  group_by(year) %>%
  summarise(
    across(everything(), 
           function(x) sum(!is.na(x))),
    .groups = "drop"
  )
view(availability)
#okay def differences
#im going to create two diff datasets
#one being the main one for analysis
#other being a full historical
#we shall see if we work on both like this going forward
#main one will be 2002, 2006, 2010, 2014, 2018, 2022
work_years <- c(2002, 2006, 2010, 2014, 2018, 2022)
gss_main <- gss_2 %>%
  filter(year %in% work_years)

#now have to examine employment status
gss_main %>%
  count(wrkstat) %>%
  arrange(desc(n))
#same as other dataset, lets push forward just using employed respondents
gss_main <- gss_main %>%
  filter(wrkstat %in% c(1, 2, 3))
#dropped 7,000 respondents 
#lets check our core variables within this one to make sure
core <- c("workfast", "overwork", "toofewwk", "wrktime", "condemnd", "mustwork",
          "famwkoff", "wrkhome", "suphelp", "supcares", "trustman", "respect")
core_a <- gss_main %>%
  group_by(year) %>%
  summarise(
    across(all_of(core), ~ sum(!is.na(.x))),
    .groups = "drop"
  )
view(core_a)
#everything is available. perfect. masterplan OTW 

#check consistency across years just like last time and see how responses are coded
table(gss_main$year, gss_main$overwork, useNA = "ifany")
#2006 most missingness (a lot 1141)
#will recode after looking at others
table(gss_main$year, gss_main$suphelp, useNA = "ifany")
#2006 again (1215)
table(gss_main$year, gss_main$famwkoff, useNA = "ifany")
#2006 again, must be from survey design or something
table(gss_main$year, gss_main$condemnd, useNA = "ifany")
#yea 2006 !!!! 
#lets just check the labels rn
attr(gss_main$condemnd, "labels")
#1 is very true, 4 not at all true
#higher values indicate fewer demands
attr(gss_main$overwork, "labels")
#1 = strongly agree, 4 is strongly disagree
attr(gss_main$suphelp, "labels")
#same as condemnd
#difference is higher levels show no confidence in supervisor
attr(gss_main$famwkoff, "labels")
#finally, one i dont recode
#1 not at all hard 4 very hard
#okay were going to check a bunch at once instead of these individual notes just to get done quicker 
#wanted to see if same as other dataset 
attr(gss_main$workfast, "labels")
attr(gss_main$toofewwk, "labels")
attr(gss_main$wrktime, "labels")
attr(gss_main$mustwork, "labels")
attr(gss_main$wrkhome, "labels")
attr(gss_main$supcares, "labels")
attr(gss_main$trustman, "labels")
attr(gss_main$respect, "labels")
#okay lets create a clean dataset with the new codings
gss_clean <- gss_main %>%
  mutate(across(all_of(core), as.numeric)) 
#now lets check if numeric went through
summary(gss_clean$overwork)
#good job isaac 
#time to reverse code
gss_clean <- gss_clean %>%
  mutate(
    overwork_r = 5 - overwork,
    toofewwk_r = 5 - toofewwk,
    workfast_r = 5 - workfast
  )
#lets see if code reversed
table(gss_clean$overwork, gss_clean$overwork_r, useNA = "ifany")
#this worked 
gss_clean <- gss_clean %>%
  mutate(
    mustwork_r = case_when(
      mustwork == 1 ~ 1,
      mustwork == 2 ~ 0,
      TRUE ~ NA_real_
    )
  )
#lets verify
table(gss_clean$mustwork, gss_clean$mustwork_r, useNA = "ifany")
# it worked
#lets check the final 
summary(gss_clean %>%
          select(
            overwork_r, toofewwk_r,
            workfast_r, mustwork_r
          ))
#had to recode condemnd but fixed now
#okay before going further, lets just TRIPLE CHECK way questions are worded
attr(gss_main$overwork, "label")
attr(gss_main$toofewwk, "label")
attr(gss_main$workfast, "label")
attr(gss_main$condemnd, "label")
attr(gss_main$wrktime, "label")
#okay need to keep condemnd original version
#going above to remove the _r version of condemnd
#lets check all the others to just make sure before doing analysis 
attr(gss_main$famwkoff, "label")
attr(gss_main$wrkhome, "label")
attr(gss_main$mustwork, "label")
attr(gss_main$suphelp, "label")
attr(gss_main$supcares, "label")
attr(gss_main$trustman, "label")
attr(gss_main$respect, "label")
#all are correct
#before going into stats, im going to create a separate unit to see if we drop all NAs how that would affect
vars <- c("overwork_r", "workfast_r", "toofewwk_r", "condemnd", "wrktime", "famwkoff", "mustwork_r", "suphelp", "supcares", "trustman", "respect")
gss_na <- gss_clean %>%
  drop_na(all_of(vars))
nrow(gss_na)
#drops about 2.4k respondents
#there was a lot of missingness with 06 and 14 earlier
#lets brainstorm
#lets check it with gss na
gss_na %>%
  count(year)
gss_clean %>%
  count(year)
#2006 dropped almost half of respondents
#i want to investigate this pesty year. 
gss_06 <- gss_clean %>%
  filter(year == 2006)
#lets check colsums
colSums(is.na(gss_06 %>%
                select(all_of(vars))))
#missingness ranges from 1138 to 1221
#its very similar across all variables 
#what do we do. 
#cleaning is done, we are going to use clean and na datasets to just see where which one fits better depending on scenario

##PHASE THREE: EXPLORATORY -----
#starting off eda 
#lets first look at workplace demands
#lets see the mean across the years for them
demand_trend <- gss_clean %>%
  group_by(year) %>%
  summarise(
    overwork = mean(overwork_r, na.rm = TRUE),
    workfast = mean(workfast_r, na.rm = TRUE),
    understaffing = mean(toofewwk_r, na.rm = TRUE)
  )
demand_trend
#overwork only slightly increased throughout years
#workfast was very consistent as well with slight increases
#same with understaffing
#lets look at support trends now 
support_trend <- gss_clean %>%
  group_by(year) %>%
  summarise(
    suphelp = mean(suphelp, na.rm = TRUE),
    supcare = mean(supcares, na.rm = TRUE),
    trustman = mean(trustman, na.rm = TRUE),
    respect = mean(respect, na.rm = TRUE)
  )
support_trend
#again not much change like last time
#family trends now
#i do imagine work at home will jump because of covid 
family_trend <- gss_clean %>%
  group_by(year) %>%
  summarise(
    timeoff = mean(famwkoff, na.rm = TRUE),
    home = mean(wrkhome, na.rm = TRUE)
  )
family_trend
#okay difficulty taking time off was stable
#working from home went from 2.22 in 2018 to 2.61 in 2022, def due to covid
#let me think of some other things before we end eda 
#lets check overtime percentage over the years? with mustwork
overtime_trend <- gss_clean %>%
  group_by(year) %>%
  summarise(
    overtime = mean(mustwork_r, na.rm = TRUE) * 100
  )
overtime_trend
#actually decreased kinda shocked
#i bet its a lot more now because economy is horrible
#lets check condmnd and wrktime too duh
pressure_trend <- gss_clean %>%
  group_by(year) %>%
  summarise(
    condemnd = mean(condemnd, na.rm = TRUE),
    wrktime = mean(wrktime, na.rm = TRUE)
  )
pressure_trend
#same as other trends outside of wrkhome
#lets do correlations i wanna get more out of eda 
correlations <- gss_na %>%
  select(all_of(vars)) %>%
  cor()
correlations
#had strongest correlation between trust and respect (.610)
#conflict demands and insufficient time positive correlation (.414)
#actually most workplace demands have positive correlation with insufficient time
#overtime had weak correlations
#EDA DONE

##PHASE FOUR: UNSUPERVISED LEARNING -----
#starting off with PCA
data_pca <- gss_na %>%
  select(all_of(vars))

pca <- prcomp(data_pca, scale. = TRUE)
summary(pca)
#first three explain almost 54% of variance, remaining explain 46%
#pc1 overall workplace difficulties
#pc2 organizational support 
#pc3 pretty strong with overtime
#first three will be used for clustering
#lets check their scores
pca_scores <- as.data.frame(pca$x[, 1:3])
head(pca_scores)
#using in clustering , we will see scores
#lets start with pam clustering 
set.seed(1)
kResult <- pam(pca_scores, k =3)
summary(kResult)
#cluster 1 = 3142
#cluster 2 = 3602
#cluster 3 = 1727
#average silhouette width .238 = weak separation between them
#cluster 1 highest width though
#lets test two clusters together 
set.seed(1)
kresult2 <- pam(pca_scores, k =2)
kresult2$silinfo$avg.width
summary(as.factor(kresult2$clustering))
#cluster 1 = 4576 
#cluster 2 = 3895
#avg silhouette width .313
#higher than three cluster solution (.238)
#test four groups
set.seed(1)
kresult4 <- pam(pca_scores, k = 4)
kresult4$silinfo$avg.width
summary(as.factor(kresult4$clustering))
#cluster 1 = 2645
#cluster 2 = 2707
#cluster 3 = 1449
#cluster 4 = 1670
#avg silhuette width = .267
#higher than three clusters, but lower than two
set.seed(1)
kresult5 <- pam(pca_scores, k = 5)
kresult5$silinfo$avg.width
summary(as.factor(kresult5$clustering))
#cluster 1 = 2206
#cluster 2 = 1583
#cluster 3 = 1336
#cluster 4 = 1553
#cluster 5 = 1793
#avg silhouette width = .275
#higher than three and four , but lower than two 
#two clusters is best
#lets attach that to our data 
gss_clusters <- gss_na %>%
  mutate(cluster = kresult2$clustering)
table(gss_clusters$cluster)
#cluster 1 contains 4576
#cluster 2 contains 3895
#lets compare the model across clusters
cluster_comparison <- gss_clusters %>%
  group_by(cluster) %>%
  summarise(across(all_of(vars), mean))
cluster_comparison
#okay i think this will be pretty useful 
#cluster 1 more favorable workplace conditions
#lower levels of overwork understaffing and conflicting demands
#cluster 2 had elevated workplace difficulties
#higher levels of workplace demands and understaffing 
#can represent greater workplace challenges
#cant see respect so lets examine
cluster_comparison %>%
  select(cluster, respect)
#similar to above with cluster 2 having difficulties
#lets just see a cluster trend 
cluster_trend <- gss_clusters %>%
  group_by(year) %>%
  summarise(
    total = n(),
    cluster2 = sum(cluster == 2),
    percentage = round(cluster2/ total* 100, 2)
  )
cluster_trend
#ranged from 44.2 to 47.7 , not much difference
# iguess nice for historical dimesnion but idk 
#unsupervised learning doneeee

##PHASE FIVE: SUPERVISED LEARNING ------
#first regression analysis
#going to analyze workplace demand trends
lm_overwork <- lm(overwork_r ~ year, data = gss_clean)
summary(lm_overwork)
#year coef = .00695, p < .001
#overwork slight increase since 02
#r squared explains .46% of variation
#stat significant but pretty weak explanatory power
#new method with quadratic, maybe follows a curve
lm_overworked <- lm(
  overwork_r ~ year + I(year^2), data = gss_clean
)
summary(lm_overworked)
#fits slightly better
#the quadratic coef is -0.0004453, p = .0216
#both models arent great
#lets compare them i guess just to see
anova(lm_overwork, lm_overworked)
#quad backs that it is slightly better
#r squared increases only .0006 like not worth involving probably
#lets do multi linear
#workplace conditions associated with overwork
lm_multi_overwork <- lm(
  overwork_r ~ toofewwk_r + condemnd + wrktime + year, data = gss_na
)
summary(lm_multi_overwork)
#wait okay this uses the same respondents so lets lowkey do gss_na
#r sauared is .1825 , explains 18.25% of variance
#stat significant with p < .001
#greater understaffing associated with overwork
#workplace demands are associated with overwork 
#insufficient time associated with overwork, largest coef of predictors
#def need to monitor insufficient time and understaffing, think they may be key
#till lot of variation unexplained though
#decision tree time , but lets think first
#lets see if we can predict reported overwork 
set.seed(1)
myIndex <- createDataPartition(gss_na$overwork_r, p = 0.7, list = FALSE)
trainSet <- gss_na[myIndex, ]
validationSet <- gss_na[-myIndex, ]
nrow(trainSet)
nrow(validationSet)
#okay worked
set.seed(1)
default_tree <- rpart(overwork_r ~ workfast_r + toofewwk_r + condemnd + wrktime +
                        mustwork_r + famwkoff + suphelp + supcares + trustman +
                        respect + year, 
                      data = trainSet,
                      method = "anova")
summary(default_tree)
#used the trainset of 5932 respondents 
#wrktime strongest variable with 66
#understaffing was next up with 24 big drop off
#support earlier regression findings
#lets see the complexity 
printcp(default_tree)
#lowest with 2 splits 
#lets do the full tree
set.seed(1)
full_tree <- rpart(overwork_r ~ workfast_r + toofewwk_r + condemnd + wrktime +
                     mustwork_r + famwkoff + suphelp + supcares + trustman +
                     respect + year,
                   data = trainSet,
                   method = "anova",
                   cp = 0,
                   minsplit = 2,
                   minbucket = 1)
summary(full_tree)
printcp(full_tree)
#okay so lowest cross val error is .80398 with 17 splits
#8 split tree a bit similar just a little higher
#complex tree def doesnt always do better
#pruned tree next, aiming for 8
pruned_tree <- prune(full_tree, cp = 0.00321)
summary(pruned_tree)
#cross val error is .81703
#insufficient time strongest predictor with 61 importance
#understaffing next but with 19
#there was a bit of a large number (943) that reported insufficient time averaged 2.87 in overwork
#333 with the fastest work pace averaged 3.08
#time pressure and staffing are useful areas for HR
#this is done 

##PHASE SIX: FORECASTING + SMOOTHING -------
#lets create a time series of average overwork across six survey waves
overwork_ts <- ts(demand_trend$overwork, start = 1, end = 6, frequency = 1)
overwork_ts
#shows same trends as earlier, pretty persistent over the years
#lets partition ts into training and validation, first four in training and last two in validation
TData <- window(overwork_ts, end = c(4))
VData <- window(overwork_ts, start = c(5))
TData
VData
#worked 
#time for exponential smoothing 
#comparing manually specified and estimated smoothing 
HUser <- ets(TData, model = "ANN", alpha = 0.2, beta = 0.15)
HCmp <- ets(TData, model = "ANN")
#summary(HUser)
#summary(HCmp)
#hm ran into error when running summary about accuracy
#same with HCmp
#well with results we have, manually model had .0717 sigma
#estimated model had .0505 sigma
#do need the accuracy to compare performance 
accuracy
#ah okay its not running from forecast package thats why 
#kinda like last project where code was running under a diff package
#forecast::accuracy(HUser)
#still not working. 
find("accuracy")
#okay its in forecast... what the freak
methods("accuracy")
#oh okay so there is no accuracy ets but just accuracy forecast okay makes a lot more sense why it was not working
#guess we evaluate how script did with after forecast
#going forward with forecast
nV <- length(VData)
fUser <- forecast(HUser, h=nV)
fCmp <- forecast(HCmp, h=nV)
#now lets see accuracy
accuracy(fUser, VData)
accuracy(fCmp, VData)
#finalmenteeee it worked 
#estimated was better with validation data
#manual had RSME of .0819 and MAE .0815
#estimate had RMSE of .0116 and MAE .0084 + lower MAPE too
#final smoothing model
HFinal <- ets(overwork_ts, model = "ANN")
forecast(HFinal, h = 1)
#forcecasted avg overwork was 2.3315 for next survey 
#80% pred interval ranged from 2.279 to 2.386
#95% pred interval ranged from 2.250 to 2.413
#ts regression next
Reg1 <- tslm(TData ~ trend)
Reg2 <- tslm(TData ~ trend + I(trend^2))
summary(Reg1)
summary(Reg2)
#linear had r squared of .8788
#avg overwork increased by .048 in training
#linear trend not significant
#quad regression had higher R squared .9153
#adjusted r goes down though to .7459
#mid results bruh
#lets compare accuracy
fReg1 <- forecast(Reg1, h=nV)
fReg2 <- forecast(Reg2, h=nV)
accuracy(fReg1, VData)
accuracy(fReg2, VData)
#linear validation RMSE was .0831 and MAE .0765
#quad validation RMSE was .1765 and MAE .1640
#linear better with validation
#automatic ANN had worst performance with validation 
#but automatic ANN was best forecasting model for the 2 waves
#final ts reg forecast
RegFin <- tslm(overwork_ts ~ trend)
forecast(RegFin, h = 1)
#final linear reg forecast was 2.3951
#80% interval range from 2.321 and 2.4688
#95% interval range from 2.2618 and 2.5285
#HR could use these results and the trends above to monitor future workload concerns (predictive)
#DONEEEE 

##PHASE SEVEN: MONTE CARLO ------
#after emailing with Dr. Jain, the goal is to simulate predicted overwork
#chapter 16 exercise 33 helped this idea and textbook and slides i adapted from
#two scenarios; see if predicter variables are related, use regression equation to predict overwork across 1000 respondents
#review regression model for sim workplace conditons
overwork_lm <- lm(overwork_r ~ toofewwk_r + condemnd + wrktime + year, data = gss_na)
#okay lets examine the historical conditions overall before simulating , need a refresh
summary(gss_na$toofewwk_r)
summary(gss_na$condemnd)
summary(gss_na$wrktime)
#understaffing stands out for sure 2.8 mean rounded
#insufficient lowest mean but had largest coef 
#dr jain said to check the relationships between predictors 
cor(gss_na[ , c("toofewwk_r", "condemnd", "wrktime")])
#so all three are positively correlated 
#likely to mean that employee reporting negative in one area will in the others too
#strongest relationship was condemnd and wrktime had strongest relationship .414
#think we sample all together to keep the conditions to the same employee
#generate random workplace conditions while preserving the relationships
set.seed(1)
sim_rows <- sample(1:nrow(gss_na), size = 1000, replace = TRUE)
sim_understaff <- gss_na$toofewwk_r[sim_rows]
sim_demand <- gss_na$condemnd[sim_rows]
sim_time <- gss_na$wrktime[sim_rows]
sim_year <- gss_na$year[sim_rows]
summary(sim_demand)
summary(sim_time)
summary(sim_understaff)
#very small diff in historical mean 
#understaffing remained highest at 2.761
sd(sim_demand)
sd(sim_time)
sd(sim_understaff)
#understaffing highest sd 
#now lets double check that the predictor relationshisp were preservered
cor(cbind(sim_understaff, sim_demand, sim_time))
#very close to the historical relationships 
#now we can use our regression to calc predicted overwork 
#going above to reg model we sued and saving it here
#lets combine this data into one dataset
sim_data <- data.frame(
  toofewwk_r = sim_understaff,
  condemnd = sim_demand,
  wrktime = sim_time,
  year = sim_year
)
sim_data
#worked
#regression model nowww
sim_overwork <- predict(overwork_lm, newdata = sim_data)
#lets check
summary(sim_overwork)
sd(sim_overwork)
#avg predicted overwork was 2.293 across 1000
#pred ranged from 1.726 to 3.209 
#sd was .322 showing variation across workplace conditions
#i think we are done here? 
#going to create a histogram to show results in viz 

##PHASE EIGHT: VISUALIZATIONS -----
#going to look at workplace demand trends from 2002 to 2022
demand_long <- demand_trend %>%
  pivot_longer(-year, names_to = "variable", values_to = "average")

ggplot(demand_long, aes(year, average, color = variable)) +
  geom_line(linewidth = 1.3) + 
  geom_point(size = 3) +
  scale_color_manual(values = c("#E76F51", "#2A9D8F", "#457B9D"),
                     labels = c("Overwork", "Understaffing", "Work Pace")) +
  labs(title = "Two Decades of Workplace Pressure",
       subtitle = "Workplace Demands Across Six GSS Waves",
       x = "Year", y = "Average Response (1 - 4)", color = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold"))
#looks gooooood 

#lets do a cluster plot with the risk profiles 
cluster_plot <- gss_clusters %>%
  group_by(cluster) %>%
  summarise(across(c(overwork_r, workfast_r, toofewwk_r, condemnd, wrktime,
                     famwkoff, suphelp, supcares, trustman, respect),
                   mean, na.rm = TRUE)) %>%
  pivot_longer(-cluster, names_to = "variable",
               values_to = "average")

ggplot(cluster_plot, aes(average, variable, fill = factor(cluster))) +
  geom_col(position = "dodge", width = 0.7) +
  scale_fill_manual(values = c("#2A9D8F", "#457"),
                    labels = c("Favorable", "Elevated Risk")) +
  labs(title = "Two Distinct Employee Workplace Profiles",
       subtitle = "Average Workplace Conditions Across PAM Clusters",
       x = "Average Response (1 - 4)", y = NULL, fill = NULL) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold"))

#pca viz now 
pca_loadings <- data.frame(variable = rownames(pca$rotation),
                           loading = pca$rotation[ ,1])

ggplot(pca_loadings, aes(reorder(variable, loading), loading, 
                         fill = loading > 0)) +
  geom_col(width = .7) +
  coord_flip() +
  scale_fill_manual(values = c("#457", "#E76F51")) +
  labs(title = "What Shapes Employee Workplace Experiences?",
       subtitle = "Principal Component 1 | 30.68% of Total Variance",
       x = NULL, y = "PC1 Loading") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none",
        plot.title = element_text(face = "bold"))

#decision tree for overwork
rpart.plot(pruned_tree,
           type = 2,
           extra = 101,
           fallen.leaves = TRUE,
           box.palette = "RdYlGn",
           shadow.col = "grey",
           main = "Workplace Conditions Predicting Employee Overwork")
#looks goooood i like it a lot and im not a fan of decision trees usually 

#lets do a ts forecast overwork plot viz 
overwork_forecast <- forecast(HFinal, h = 1)
plot(overwork_forecast,
     main = "Forecasting Employee Overwork",
     xlab = "GSS Survey Wave",
     ylab = "Average Overwork Score (1 - 4)",
     col = "#457",
     fcol = "#E76F51",
     flwd = 3,
     shadecols = c("#A8DADC", "#D8EFF0"))
#looks okay, we shall see
#i want to do a viz with employee risk trends
#a ts line chart could be good with that
names(cluster_trend)
ggplot(cluster_trend, aes(x = year, y = percentage)) +
  geom_line(color = "#E76F51", linewidth = 1.3) +
  geom_point(color = "#457", size = 3.5) +
  scale_x_continuous(breaks = c(2002, 2006, 2010, 2014, 2018, 2022)) +
  labs(title = "Workplace Risk Across Two Decades",
       subtitle = "Percentage of Employees in the Elevated-Risk Cluster",
       x = "Survey Year", y = "Employees (%)") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold"))
#looks decent , we shall see if use
#think i may be done, six should be enough 

#histogram from monte carlo
hist(sim_overwork,
     main = "Monte Carlo Simulation: Predicted Employee Overwork",
     xlab = "Predicted Overwork Score",
     col = "skyblue",
     border = "white")


