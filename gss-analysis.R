#COSC 6520 PROJECT ONE
#PEOPLE ANALYTICS: EMPLOYEE SUSTAINABILITY
#Research Question: What makes work sustainable in the U.S.?
#9/6/26
#Using a dataset from GSS and their 2022 report

##PHASE ZERO: LOAD ENVIRONMENT ---------

#clearing directory
rm(list=ls())

#found a dataset but downlaod in stata
#searched up how to convert in R
#haven library: https://haven.tidyverse.org/reference/read_dta.html
library(tidyverse)
library(haven)
library(caret)
library(klaR)
library(pROC)
library(rpart)
library(rpart.plot)

gss_raw <- read_dta("~/Desktop/GSS2022.dta")
#4149 respondents and 1297 variables 

##PHASE ONE: DATA MANAGEMENT & CLEANING -----------
#went through codebook and saw which variables i want to keep included in the analysis for this project
#build new df
gss_clean <- gss_raw %>%
  dplyr::select(
    id, year, wtssnrps_as, age, sex, race, hispanic, educ, degree, wrkstat, hrs1, yearsjob, occ10, indus10, wrktype, workfast, overwork, toofewwk, wrktime, condemnd, mustwork, wkvsfam, famvswk, wkdecide, wkfreedm,knowschd1, suphelp, supcares, trustman, strmgtsup, spvtrfair, cowrkhlp, cowrkint, teamsafe, respect, hlpequip, haveinfo, wkpraise, fairearn, waypaid, fringeok, jobsecok, opdevel, promtefr, promteok, learnnew, wrkmeangfl, proudemp, myskills, stress, stress12, mntlhlth, usedup, nointerest, slpprblm, hrsrelax, satjob1, trynewjb, prodctiv, misswork, worksick
  )
#ran into issue, figured out its because i moved all my libraries up here. going to change select to dplyr select.
#dplyr select: https://dplyr.tidyverse.org/reference/select.html
#now have 61 variables in comparison to 1297, maybe for project two there will be more 
#lets decide what respondents we keep based off NAs and what not
table(gss_clean$wrkstat, useNA = "ifany")
table(as_factor(gss_clean$wrkstat), useNA = "ifany")
#okay so only 2444 respondents had a job at the time
#lets fix data to resemble that for rest of project
gss_clean <- gss_clean %>%
  filter(wrkstat %in% c(1, 2, 3))
#now set to 2444 respondents 
#for my missing data, theres sections from the tables that list no answer, skipped, dont know
#i think i will make those say NA eventually
#lets first look at how they are stored to see how we want to go with cleaning though
unique(gss_clean$satjob1)
attributes(gss_clean$satjob1)
#on a 1-4 scale, then other inputs are NA and not numerical
#it looks like the reserve codes are already stored as NA
#lets see it as a table
table(gss_clean$satjob1, useNA = "ifany")
#output puts them as na already
#lets see if that is consistent
table(gss_clean$stress, useNA = "ifany")
#stress is a 1-5 scale, na are output
table(gss_clean$trynewjb, useNA = "ifany")
#1-3 scale, na output
#looks very consistent for handling NAs so not sure if i will even have to clean that very much
#the missingness is present though, lets run a count
#used colsums and colmeans to calculate missing counts/percentages
#col source: https://stat.ethz.ch/R-manual/R-devel/library/base/html/colSums.html 
missing_count <- colSums(is.na(gss_clean))
missing_count
sort(missing_count, decreasing = TRUE)
#going to convert into percentage, easier to understand really how much is missing
missing_per <- colMeans(is.na(gss_clean)) * 100
sort(missing_per, decreasing = TRUE)
#lets create an audit table for this and analyze after, going to round percentage too
missing_aud <- data.frame(
  variable = names(gss_clean),
  missing_n = missing_count,
  missing_p = round(missing_per, 1)
)
missing_aud <- missing_aud %>%
  arrange(desc(missing_p))
missing_aud
#stress12 missing 57% of data is an outlier, with next largest being 19.1, still bigger than i would like though
#also already have stress as one, so feel like we can drop stress12
gss_clean <- gss_clean %>%
  dplyr::select(-stress12)
#same as line 31
#first variable to go after initial, will prob remove more right now though
#lets look at some potential cuts through their variable definitions
#going to go through all of these
attr(gss_clean$suphelp, "label")
attr(gss_clean$supcares, "label")
#distinguish diff between two
attr(gss_clean$trustman, "label")
attr(gss_clean$strmgtsup, "label")
attr(gss_clean$spvtrfair, "label")
#do we need all of these
#keep for now
attr(gss_clean$cowrkhlp, "label")
attr(gss_clean$cowrkint, "label")
attr(gss_clean$teamsafe, "label")
attr(gss_clean$respect, "label")
attr(gss_clean$hlpequip, "label")
attr(gss_clean$haveinfo, "label")
attr(gss_clean$wkpraise, "label")
attr(gss_clean$wkdecide, "label")
attr(gss_clean$wkfreedm, "label")
#distinguish diff between two
attr(gss_clean$knowschd1, "label")
#not deciding on all yet, but cutting teamsafe because not really applicable in this question
#also cutting knowschd1 because it isnt central enough for this
gss_clean <- gss_clean %>%
  dplyr::select(-teamsafe, -knowschd1)
#same as line 31
#checking others now 
attr(gss_clean$waypaid, "label")
attr(gss_clean$fringeok, "label")
attr(gss_clean$opdevel, "label")
attr(gss_clean$promtefr, "label")
attr(gss_clean$promteok, "label")
#distinguish diff between two
attr(gss_clean$proudemp, "label")
attr(gss_clean$myskills, "label")
#dropping way paid, should have earlier. 
#may choose between opdevel and learnnew soon
gss_clean <- gss_clean %>%
  dplyr::select(-waypaid)
#same as 31
#need to understand all of the coding for variables so that we can see what directions their values go towards (1-4, 4-1, etc.)
##PHASE TWO: VARIABLE CODING -------
#create tables to do inspection
table(as_factor(gss_clean$workfast), useNA = "ifany")
table(gss_clean$workfast, useNA = "ifany")
#labeled 1-4, 1 being strongly agree and 4 being strongly disagree
#might reverse this later on 
table(as_factor(gss_clean$overwork), useNA = "ifany")
table(gss_clean$overwork, useNA = "ifany")
#same direction as previous one, we will prob reverse all then
#let me check a few others before making decision that they all are like this
table(as_factor(gss_clean$toofewwk), useNA = "ifany")
table(gss_clean$toofewwk, useNA = "ifany")
#same way
table(as_factor(gss_clean$suphelp), useNA = "ifany")
table(gss_clean$suphelp, useNA = "ifany")
#same way
table(as_factor(gss_clean$stress), useNA = "ifany")
table(gss_clean$stress, useNA = "ifany")
#same way
table(as_factor(gss_clean$trynewjb), useNA = "ifany")
table(gss_clean$trynewjb, useNA = "ifany")
#same way
#recheck job sat and then make decision
table(as_factor(gss_clean$satjob1), useNA = "ifany")
table(gss_clean$satjob1, useNA = "ifany")
#same way
#i would rather it be reversed because that makes a lot more sense to me and in general in my opinion
#i have to research how to though
#input source: https://www.reddit.com/r/AskStatistics/comments/fr4qxq/need_help_with_reverse_coding_in_r/
#lets test with one variable to see if it works
gss_clean <- gss_clean %>%
  mutate(workfast_rev = 5 - workfast)
#lets see
table(gss_clean$workfast, gss_clean$workfast_rev)
#okay it worked, lets do for others that i did now
#lets do all these variables first
gss_clean <- gss_clean %>%
  mutate(
    overwork_rev = 5 - overwork,
    toofewwk_rev = 5 - toofewwk,
    suphelp_rev = 5 - suphelp,
    stress_rev = 6 - stress,
    trynewjb_rev = 4 - trynewjb,
    satjob_rev = 5 - satjob1
  )
#lets verify
table(gss_clean$overwork, gss_clean$overwork_rev)
#worked, cool trick that I learned today
#should verify the ones with a diff number too prob
table(gss_clean$stress, gss_clean$stress_rev)
#okay this worked too so we are safeeee
#need to check other variables to do the same then
#lets start with these 
table(as_factor(gss_clean$wrktime), useNA = "ifany")
table(gss_clean$wrktime, useNA = "ifany")
table(as_factor(gss_clean$condemnd), useNA = "ifany")
table(gss_clean$condemnd, useNA = "ifany")
table(as_factor(gss_clean$mustwork), useNA = "ifany")
table(gss_clean$mustwork, useNA = "ifany")
table(as_factor(gss_clean$wkvsfam), useNA = "ifany")
table(gss_clean$wkvsfam, useNA = "ifany")
table(as_factor(gss_clean$famvswk), useNA = "ifany")
table(gss_clean$famvswk, useNA = "ifany")
#as predicted, all need to be reversed 
#lets fix direction of these
gss_clean <- gss_clean %>%
  mutate(
    wrktime_rev = 5 - wrktime,
    condemnd_rev = 5 - condemnd,
    mustwork_rev = 3 - mustwork,
    wkvsfam_rev = 5 - wkvsfam,
    famvswk_rev = 5 - famvswk
  )
#lets verify it worked
table(gss_clean$wrktime, gss_clean$wrktime_rev)
#worked
#now lets do the workplace resource variables
#check the scales
table(as_factor(gss_clean$supcares), useNA = "ifany")
table(gss_clean$supcares, useNA = "ifany")
table(as_factor(gss_clean$trustman), useNA = "ifany")
table(gss_clean$trustman, useNA = "ifany")
table(as_factor(gss_clean$strmgtsup), useNA = "ifany")
table(gss_clean$strmgtsup, useNA = "ifany")
#unique, this one is coded like how i want them to be
table(as_factor(gss_clean$spvtrfair), useNA = "ifany")
table(gss_clean$spvtrfair, useNA = "ifany")
table(as_factor(gss_clean$cowrkhlp), useNA = "ifany")
table(gss_clean$cowrkhlp, useNA = "ifany")
table(as_factor(gss_clean$cowrkint), useNA = "ifany")
table(gss_clean$cowrkint, useNA = "ifany")
table(as_factor(gss_clean$respect), useNA = "ifany")
table(gss_clean$respect, useNA = "ifany")
table(as_factor(gss_clean$hlpequip), useNA = "ifany")
table(gss_clean$hlpequip, useNA = "ifany")
table(as_factor(gss_clean$haveinfo), useNA = "ifany")
table(gss_clean$haveinfo, useNA = "ifany")
table(as_factor(gss_clean$wkpraise), useNA = "ifany")
table(gss_clean$wkpraise, useNA = "ifany")
table(as_factor(gss_clean$wkdecide), useNA = "ifany")
table(gss_clean$wkdecide, useNA = "ifany")
table(as_factor(gss_clean$wkfreedm), useNA = "ifany")
table(gss_clean$wkfreedm, useNA = "ifany")
#all the rest are reverse so time to do it
gss_clean <- gss_clean %>%
  mutate(
    supcares_rev = 5 - supcares,
    trustman_rev = 5 - trustman,
    spvtrfair_rev = 5 - spvtrfair,
    cowrkhlp_rev = 5 - cowrkhlp,
    cowrkint_rev = 5 - cowrkint,
    respect_rev = 5 - respect,
    hlpequip_rev = 5 - hlpequip,
    haveinfo_rev = 5 - haveinfo,
    wkpraise_rev = 4 - wkpraise,
    wkdecide_rev = 5 - wkdecide,
    wkfreedm_rev = 5 - wkfreedm
  )
#done
#lets verify
table(gss_clean$supcares, gss_clean$supcares_rev)
#worked
#next is employee reward variables 
#lets check 
table(as_factor(gss_clean$fairearn), useNA = "ifany")
table(gss_clean$fairearn, useNA = "ifany")
#this one is good 
table(as_factor(gss_clean$fringeok), useNA = "ifany")
table(gss_clean$fringeok, useNA = "ifany")
table(as_factor(gss_clean$jobsecok), useNA = "ifany")
table(gss_clean$jobsecok, useNA = "ifany")
table(as_factor(gss_clean$opdevel), useNA = "ifany")
table(gss_clean$opdevel, useNA = "ifany")
table(as_factor(gss_clean$promtefr), useNA = "ifany")
table(gss_clean$promtefr, useNA = "ifany")
table(as_factor(gss_clean$promteok), useNA = "ifany")
table(gss_clean$promteok, useNA = "ifany")
table(as_factor(gss_clean$learnnew), useNA = "ifany")
table(gss_clean$learnnew, useNA = "ifany")
table(as_factor(gss_clean$wrkmeangfl), useNA = "ifany")
table(gss_clean$wrkmeangfl, useNA = "ifany")
table(as_factor(gss_clean$proudemp), useNA = "ifany")
table(gss_clean$proudemp, useNA = "ifany")
table(as_factor(gss_clean$myskills), useNA = "ifany")
table(gss_clean$myskills, useNA = "ifany")
#yup, all need to be reversed
gss_clean <- gss_clean %>%
  mutate(
    fringeok_rev = 5 - fringeok,
    jobsecok_rev = 5 - jobsecok,
    opdevel_rev = 5 - opdevel,
    promtefr_rev = 5 - promtefr,
    promteok_rev = 5 - promteok,
    learnnew_rev = 5 - learnnew,
    wrkmeangfl_rev = 5 - wrkmeangfl,
    proudemp_rev = 5 - proudemp,
    myskills_rev = 5 - myskills
  )
#verify
table(gss_clean$jobsecok, gss_clean$jobsecok_rev)
#good
#wellbeing/consequences next
table(as_factor(gss_clean$mntlhlth), useNA = "ifany")
table(gss_clean$mntlhlth, useNA = "ifany")
#okay so forgot this was a day count, keeping
table(as_factor(gss_clean$usedup), useNA = "ifany")
table(gss_clean$usedup, useNA = "ifany")
table(as_factor(gss_clean$nointerest), useNA = "ifany")
table(gss_clean$nointerest, useNA = "ifany")
#this one is good
table(as_factor(gss_clean$slpprblm), useNA = "ifany")
table(gss_clean$slpprblm, useNA = "ifany")
table(as_factor(gss_clean$hrsrelax), useNA = "ifany")
table(gss_clean$hrsrelax, useNA = "ifany")
#numerical, keeping
table(as_factor(gss_clean$prodctiv), useNA = "ifany")
table(gss_clean$prodctiv, useNA = "ifany")
table(as_factor(gss_clean$misswork), useNA = "ifany")
table(gss_clean$misswork, useNA = "ifany")
#keeping
table(as_factor(gss_clean$worksick), useNA = "ifany")
table(gss_clean$worksick, useNA = "ifany")
#keeping
#okay only have to reverse a few this time
gss_clean <- gss_clean %>%
  mutate(
    usedup_rev = 6 - usedup,
    slpprblm_rev = 5 - slpprblm,
    prodctiv_rev = 5 - prodctiv
  )
#verify
table(gss_clean$usedup, gss_clean$usedup_rev)
#good 
#further thinking about it, going to keep rev
#gives me a paper trail to think about what they could have meant before if any mistakes in exploratory analysis
##PHASE THREE: EXPLORATORY DATA ANALYSIS ------
#time to exploreeee
#going to examine some of the demos first before anything 
#lets see ranges with age, hrs, and yearsjob
summary(gss_clean$age)
#from 18-83, 151 nas
summary(gss_clean$hrs1)
#from 0-89 (89 is insane), 124 nas
summary(gss_clean$yearsjob)
#from .25-58, 91 nas
#lets see frequencies of other demos
table(gss_clean$sex, useNA = "ifany")
table(gss_clean$race, useNA = "ifany")
table(gss_clean$degree, useNA = "ifany")
table(gss_clean$wrkstat, useNA = "ifany")
#okay shouldve used the other tables
table(as_factor(gss_clean$sex), useNA = "ifany")
table(as_factor(gss_clean$race), useNA = "ifany")
table(as_factor(gss_clean$degree), useNA = "ifany")
table(as_factor(gss_clean$wrkstat), useNA = "ifany")
#okay lets make some characteristic notes based off all of this
#2444 employed respondents
#median age is 41, mean is 42.58
#median hrs work a week is 40, mean is 39.94
#median years at job is 4, mean is 7 (big gap)
#1904 full time workers
#424 part time workers
#116 away from work rn
#big discrepancy between white respondents and black/other, could be used in limitations for sure
#degree really ranges from less than hs to graduate with most being hs and bachelors 
#we should round the wrkstat as a percentage to view easier or maybe just for me rn
round(prop.table(table(as_factor(gss_clean$wrkstat))) * 100, 1)
#77.9% are full time while 17.3% are part time
#4.7% are away from work 

#lets look at our outcome variables and see how we want to incorporate them into the models
#job satisfaction first
table(as_factor(gss_clean$satjob1), useNA = "ifany")
round(prop.table(table(as_factor(gss_clean$satjob1))) * 100, 1)
#now intent to leave
table(as_factor(gss_clean$trynewjb), useNA = "ifany")
round(prop.table(table(as_factor(gss_clean$trynewjb))) * 100, 1)
#okay creating notes to look back on later
#88.2% are satisfied with their jobs
#but 41.3% are at least somewhat likely to leave their jobs
#okay wait i messed up
#i didnt use the satjob_rev
#redo
table(as_factor(gss_clean$satjob_rev), useNA = "ifany")
round(prop.table(table(as_factor(gss_clean$satjob_rev))) * 100, 1)
table(as_factor(gss_clean$trynewjb_rev), useNA = "ifany")
round(prop.table(table(as_factor(gss_clean$trynewjb_rev))) * 100, 1)
#okay that didnt change anything
#def have to analyze both and see which workplace factors are associated with them
#i do wonder if satisfied workers are thinking about leaving too though, due to the difference in numbers
#lets view this relationship
round(prop.table(table(gss_clean$satjob_rev, gss_clean$trynewjb_rev), margin = 1) * 100, 1)
#53% of not at all satisfied workers were very likely to have an intent to leave
#44.9% of not too satisfied workers were very likely to have  an intent to leave
#78.1% of very satisfied had zero intent to leave
#18.2% of not at all satisfied had zero intent to leave too, i find this interesting but makes sense with how harsh economy can be 
#gotta put food on the table
#another interesting one is that 21.9% of very satisfied consider leaving their job for a new one
#some interesting results definitely 
#may put this table into report 
#******** for report

#hopping into job demands 
#lets view them as percentages to get a good idea
round(prop.table(table(gss_clean$workfast_rev)) * 100, 1)
#66% have to work fast
round(prop.table(table(gss_clean$overwork_rev)) * 100, 1)
#35% have too much work to do their job well
round(prop.table(table(gss_clean$toofewwk_rev)) * 100, 1)
#64% reported insufficient staffing, this is a big result imo 
round(prop.table(table(gss_clean$wrktime_rev)) * 100, 1)
round(prop.table(table(gss_clean$condemnd_rev)) * 100, 1)
round(prop.table(table(gss_clean$mustwork_rev)) * 100, 1)
#23% extra hours are mandatory
round(prop.table(table(gss_clean$wkvsfam_rev)) * 100, 1)
#43% report work conflicts with family
round(prop.table(table(gss_clean$famvswk_rev)) * 100, 1)
#31% report family conflicts with work
#now its finally time for some relationships !!!!!
#i think based off just looking at percentages and guessing, im going to choose overwork, staffing shortage, and work family for relationships with satisfaction
round(prop.table(table(gss_clean$overwork_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#very satisfied goes from 64.9% of not overwork to 28.8% of very overwork
#its interesting to even think that 29% are very satisfied even with being that overworked
round(prop.table(table(gss_clean$toofewwk_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#same trend, staffing shortages goes from 64.9% to 33.5%
#still shocking that many are still very satisfied
round(prop.table(table(gss_clean$wkvsfam_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#goes from 58.2% to 27.1%, guess some people are fine with being away

#now lets explore workplace resource factors
round(prop.table(table(gss_clean$suphelp_rev)) * 100, 1)
#85% reported helpful supervisors
round(prop.table(table(gss_clean$supcares_rev)) * 100, 1)
#83% reported supervisor cares
round(prop.table(table(gss_clean$trustman_rev)) * 100, 1)
#80% trust their management
round(prop.table(table(gss_clean$spvtrfair_rev)) * 100, 1)
#90% reported fairness from supervisor, huge number
round(prop.table(table(gss_clean$cowrkhlp_rev)) * 100, 1)
#88% reported coworkers helpfulness
round(prop.table(table(gss_clean$respect_rev)) * 100, 1)
#91% felt respected at work, this is great news
round(prop.table(table(gss_clean$hlpequip_rev)) * 100, 1)
#85% reported helpful equipment
round(prop.table(table(gss_clean$wkfreedm_rev)) * 100, 1)
#86% felt freedom to do their work the way they want to
#overwhelmingly positive workplace resources are within this 
#expected more of a range
#same as above, ill choose management trust, coworkers help, and respect
round(prop.table(table(gss_clean$trustman_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#73% at highest trust were very satisfied whereas 15% were at the lowest and still satisfied
round(prop.table(table(gss_clean$cowrkhlp_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#64% at highest helpfulness were very satisfied as 21% at lowest were still
round(prop.table(table(gss_clean$respect_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#68% at highest respect were very satisfied BUT only 8% at lowest were, this is a good finding and differentiates from the other two
#overall greater workplace resources tend to higher satisfaction

#now for rewards/dev factors
round(prop.table(table(gss_clean$fringeok_rev)) * 100, 1)
#72% report good fringe benefits
round(prop.table(table(gss_clean$opdevel_rev)) * 100, 1)
#79% report good opportunities to develop
round(prop.table(table(gss_clean$promtefr_rev)) * 100, 1)
#72% report fair promotions
round(prop.table(table(gss_clean$wrkmeangfl_rev)) * 100, 1)
#87% report meaningful work
round(prop.table(table(gss_clean$proudemp_rev)) * 100, 1)
#89% report pride in their work
#going to use develop, promotions, meaningful work
round(prop.table(table(gss_clean$opdevel_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#68% at highest level are very satisfied, goes down to 18% at lowest
round(prop.table(table(gss_clean$promtefr_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#71% at highest level are very satisfied, goes down to 20% at lowest
round(prop.table(table(gss_clean$wrkmeangfl_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#71% at highest level are very satisfied, BUT goes down to 8% at lowest

#alright lets do wellbeing then maybe end there with exploratory
#few of these are summaries but just gon run the non ones rn
round(prop.table(table(gss_clean$usedup_rev)) * 100, 1)
#38% report higher exhaustion
round(prop.table(table(gss_clean$nointerest)) * 100, 1)
#loss of interest isnt that common, about 10%
round(prop.table(table(gss_clean$slpprblm_rev)) * 100, 1)
#61% of workers report higher sleep problems
#not good
round(prop.table(table(gss_clean$usedup_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#73% at lowest exhaustion are very satisfied, goes down to 25% at highest
#kinda shocks me even 25 are still very satisfied
round(prop.table(table(gss_clean$nointerest, gss_clean$satjob_rev), margin = 1) * 100, 1)
#54% at lowest no interest are very satisfied but at highest no interest it is 20%
#same as above with shock
round(prop.table(table(gss_clean$slpprblm_rev, gss_clean$satjob_rev), margin = 1) * 100, 1)
#64% at lowest sleep problem report high satisfaction, 36% with high sleep problem still satisfied
#kinda crazy
#stopping here today
##PHASE FOUR: PCA & REGRESSIONS ------
#time to create PCA, lets cook
#going to just go off of the prcomp syntax prob just with variation
#okay so we should not use our satisfaction and intent to leave bc theyre outcome variables
#okay going to make a separate pca dataset to start to just not mess anything up with gssclean
data_pca <- gss_clean %>%
  dplyr::select(workfast_rev, overwork_rev, toofewwk_rev, wrktime_rev, condemnd_rev, mustwork_rev, wkvsfam_rev, famvswk_rev, suphelp_rev, supcares_rev, trustman_rev, cowrkhlp_rev, strmgtsup, cowrkint_rev, respect_rev, hlpequip_rev, haveinfo_rev, wkpraise_rev, wkdecide_rev, wkfreedm_rev, fringeok_rev, jobsecok_rev, opdevel_rev, promtefr_rev, promteok_rev, learnnew_rev, wrkmeangfl_rev, proudemp_rev, myskills_rev, stress_rev, usedup_rev, nointerest, slpprblm_rev)
#same as 31
#so 33 variables in that one, i didnt include hrsrelax and mntlhlth due to those not being ordinal 
#diff scales so lets check like syntax
#found a shortcut from checking individually
#i dont want to run all separately so going to run all using apply
#apply: https://stat.ethz.ch/R-manual/R-devel/library/base/html/apply.html
apply(data_pca, 2, var, na.rm = TRUE)
#yea variance is over the place due to diff scales per variable
#lets run a complete pca set to remove any NAs
complete_pca <- na.omit(data_pca)
#went down to 1941 observations, still valid 
#going to use the syntax prcomp
prcomp(complete_pca, scale. = TRUE)
summary(prcomp(complete_pca, scale. = TRUE))
plot(prcomp(complete_pca, scale. = TRUE))
#okay so lets try to make sense of all of this real quick
#PC1 explains 27.95%, PC2 explains 9.15%, PC3 explains 4.48%, PC4 explains 4.13%, PC5 explains 3.49%
#in total, 52.4% variance explained
#variance significantly decreases as we go, have to figure out what the underlying issue is probably
#PC1 has a lot of workplace resource variables moving together it seems
#also has wellbeing ones moving oppositely
#PC2 seems more job demand related 
#do i even keep this or just keep it in here and not involve it 

#pca_results <- prcomp(complete_pca, scale = TRUE)
#pca_results$rotation
#wait i already did this basically, brain fart from time away
#i dont think theres enough usage for PCA and principal components for me to utilize this effectively for my project

##okay time for regression
#start with individual linear regressions , satisfaction first
lm_trust <- lm(satjob_rev ~ trustman_rev, data = gss_clean)
summary(lm_trust)
#okay there is a positive relationship here
#coefficient is .462 = each 1 point increase in trust associates to .46 increase in satisfaction
#statistically significant too with p 
#lets do overwork next 
lm_overwrk <- lm(satjob_rev ~ overwork_rev, data = gss_clean)
summary(lm_overwrk)
#this has a negative relationship
#coefficent is -.226 = each 1 point increase in overwrk associates to .23 decrease in satisfaction
#statistically significant too with p
#meaningful work next
lm_meaning <- lm(satjob_rev ~ wrkmeangfl_rev, data = gss_clean)
summary(lm_meaning)
#positive relationship
#coefficient is .562 = each 1 point increase associates to .56 increase in satisfaction
#statistically significant as well 
#all have been, thats a change from last project lol in 6510
#lets do exhaustion last
lm_exhaust <- lm(satjob_rev ~ usedup_rev, data = gss_clean)
summary(lm_exhaust)
#they have a negative relationship
#coefficient is -.219 = 1 point increase associates to .22 decrease in satisfaction
#statistically significant
#lets see how they perform together 
lm_multi <- lm(
  satjob_rev ~ trustman_rev + overwork_rev + wrkmeangfl_rev + usedup_rev, 
  data = gss_clean
)
summary(lm_multi)
# all four are still statistically significant together, HUGE NEWS
#41.6% of variation in job satisfaction explained 
#creating binary variable for trynewjb
#0 = not at all likely to seek new job, 1= somewhat/very likely to seek new job
gss_clean$trynewjb_rev <- ifelse(
  gss_clean$trynewjb_rev == 1, 0,
  ifelse(gss_clean$trynewjb_rev %in% c(2, 3), 1, NA)
)

#time for logistic
#we will use trynewjb here
log_trust <- glm(
  trynewjb_rev ~ trustman_rev,
  data = gss_clean,
  family = binomial
)

summary(log_trust)
#negative relationship betweeen management trust and trynewjb
#coefficient is -.607 
#p is <.001
#so higher management trsut = lower odds of trying new job
#need OR for size
exp(coef(log_trust))
exp(confint(log_trust))
#okay final results for the management trust log 
#or is .545 
#each 1 point increase associates to a 45.5% lower odds of a employee being likely to try new job search
#so higher management trust = higher satisfaction, lower odds to trying new job
#now lets do overwork
log_overwork <- glm(
  trynewjb_rev ~ overwork_rev,
  data = gss_clean,
  family = binomial
)

summary(log_overwork)
exp(coef(log_overwork))
exp(confint(log_overwork))
#for overwork logistic regression
#coefficient is .4
#p is <.001
#or is 1.492
#each 1 point increase associates to a 49.2% higher odds of a employee being likely to try new job search
#so increase in overwork = higher odds to search new job

#now lets do meaningful work
log_meaning <- glm(
  trynewjb_rev ~ wrkmeangfl_rev,
  data = gss_clean,
  family = binomial,
)

summary(log_meaning)
exp(coef(log_meaning))
exp(confint(log_meaning))
#for meaningful work log 
#coefficient is -.695
#p is <.001
#or is .499
#each 1 point increase assocaites to a 50.1% lower odds of a employee being likely to try new job search
#so increase in meaningful work = lower odds to search new job

#now exhaustion then multi
log_exhaust <- glm(
  trynewjb_rev ~ usedup_rev,
  data = gss_clean,
  family = binomial
)

summary(log_exhaust)
exp(coef(log_exhaust))
exp(confint(log_exhaust))
#for exhaustion log
#coefficient is .262
#p is <.001
#or is 1.299
#each 1 point increase associates to a 29.9% higher odds of a employee being likely to try new job search
#so more exhaustion = higher odds to search new job 

#multivariable log regress now
log_multi <- glm(
  trynewjb_rev ~ trustman_rev + overwork_rev + wrkmeangfl_rev + usedup_rev,
  data = gss_clean,
  family = binomial
)

summary(log_multi)
exp(coef(log_multi))
exp(confint(log_multi))
#all four are still statistically significant together
#management: or is .705, p is <.001
#each 1 point increase associates with 29.5% lower odds
#overwork: or is 1.321, p is <.001
#each 1 point increase assocaites with 32.1% higher odds
#meaningful work: or is .614, p is <.001
#each 1 point increase associates with 38.6% lower odds
#exhaustion: or is 1.122, p is .005 (unique)
#each 1 point increase associates with 12.2% higher odds 
#effects became smaller when grouped together, probably something there but still significant results
##PHASE FIVE: NEW TECHNIQUES FROM 6520 ------
#time for KNN 
#need to create separate for models
knn_data <- gss_clean[ ,c("overwork_rev", "wkvsfam_rev", "trustman_rev", "suphelp_rev", "respect_rev", "opdevel_rev", "wrkmeangfl_rev", "proudemp_rev", "usedup_rev", "slpprblm_rev", "trynewjb_rev")]
knn_data <- na.omit(knn_data)
table(knn_data$trynewjb_rev)
#okay worked, 58.5% are not likely to search for new job in this without missingness
#now we have to scale like script
data1 <- scale(knn_data[, 1:10])
data1 <- data.frame(data1, knn_data$trynewjb_rev)
colnames(data1)[11] <- "trynewjb_rev"
data1$trynewjb_rev <- as.factor(data1$trynewjb_rev)

str(data1)
#all set 
#still just goint to follow script to partition
set.seed(1)
#myindex <- createDataPartition(data1$trynewjb_rev, p = 0.6, list = FALSE)
myindex <- createDataPartition(data1$trynewjb_rev, p = 0.6, list = FALSE)
train <- data1[myindex,]
validation <- data1[-myindex,]

dim(train)
dim(validation)
#worked for 60/40
table(train$trynewjb_rev)
table(validation$trynewjb_rev)
#okay looks great 
#going to do the ten fold
myctrl <- trainControl(method = "cv", number = 10)
mygrid <- expand.grid(.k = c(1:10))
set.seed(1)

knn_fit <- train(
  trynewjb_rev ~ .,
  data = train,
  method = "knn",
  trControl = myctrl,
  tuneGrid = mygrid
)

summary(knn_fit)
knn_fit
#well theres a problem 
#the classes has 3 when we need 2
table(gss_clean$trynewjb_rev, useNA = "ifany")
#what happened
#i am so confused cause it was binary before... 
table(as_factor(gss_clean$trynewjb), gss_clean$trynewjb_rev, useNA = "ifany")
#well maybe i just didnt save when i did it 
#going above to make binary cause i legit did logistic with it
#good now
#okay bet thank god
#k = 10 had highest accuracy cross validation = 65.42%
#kappa = 0.255
#cross validation accuracy improved as k did
#next one is validation 
knn_class <- predict(
  knn_fit, 
  newdata = validation
)

confusionMatrix(
  knn_class,
  validation$trynewjb_rev,
  positive = "1"
)
#63.3% validation accuracy
#the sensitivitiy is an issue though with 38.5%
#knn improves on accuracy but sensitivity is a weakness
#now time for probabilities 
knn_classprob <- predict(
  knn_fit,
  newdata = validation,
  type = "prob"
)
knn_classprob

roc_object <- roc(
  validation$trynewjb_rev,
  knn_classprob[ ,2]
)
plot.roc(roc_object)
auc(roc_object)
confusionMatrix(
  as.factor(ifelse(knn_classprob[ ,2] > 0.25, "1", "0")),
  validation$trynewjb_rev,
  positive = "1"
)
#final KNN results i believe
#the auc shows that the model has ability to separate two classes but its not that strong
#we will debate to use it or not, original will be better 
#the original model is better, this one has higher sensitivity and lower accuracy
#lets start naive bayes 
set.seed(1)
nb_fit <- train(
  trynewjb_rev ~ .,
  data = train,
  method = "nb",
  trControl = myctrl
)
nb_fit
#okay highest cross validation accuracy is 66.73%
#a bit higher than KNN
#got a bunch of warnings about it too 
warnings()
#time to validate 
nb_class <- predict(
  nb_fit, 
  newdata = validation
)
confusionMatrix(
  nb_class,
  validation$trynewjb_rev,
  positive = "1"
)
#nb accuracy is 64.83%
#sensitivity is 31.58%
#better accuracy, worse sensitivity than knn
#probability time
nb_classprob <- predict(
  nb_fit,
  newdata = validation,
  type = "prob"
)
nb_classprob

nb_roc <- roc(
  validation$trynewjb_rev,
  nb_classprob[ ,2]
  )
plot.roc(nb_roc)
auc(nb_roc)
#auc is .7067, higher than knn
#running cutoff
confusionMatrix(
  as.factor(ifelse(nb_classprob[ ,2] > .25, "1", "0")),
  validation$trynewjb_rev,
  positive = "1"
)
#okay lots of improvements here
#sensitivity up to 51.25% and specificity down to 77.21%
#accuracy went up 2%
#.25 cutoff is more useful most likely 
#time for DECISION TREES 
#going to run the default one first
set.seed(1)
default_tree <- rpart(
  trynewjb_rev ~ .,
  data = train,
  method = "class"
)

summary(default_tree)

prp(
  default_tree,
  type = 1,
  extra = 1,
  under = TRUE
)
#now run full tree
set.seed(1)
full_tree <- rpart(
  trynewjb_rev ~ .,
  data = train,
  method = "class",
  cp = 0,
  minsplit = 2,
  minbucket = 1
)
summary(full_tree)

prp(
  full_tree,
  type = 1,
  extra = 1,
  under = TRUE
)
printcp(full_tree)
#that plot is huge, looks like eren jeagar 
#min cross error is .82689
#occurs at 15 and 35 splits
#use 7 tree split due to simplest
#time to prune 
prune_tree <- prune(
  full_tree,
  cp = .0056
)

prp(
  prune_tree,
  type = 1,
  extra = 1,
  under = TRUE
)
#okay plot looks way better 
#lets validate it 
predicted_class <- predict(
  prune_tree,
  validation,
  type = "class"
)

confusionMatrix(
  predicted_class,
  validation$trynewjb_rev,
  positive = "1"
)
#validation accuracy is 63.45%
#sensitivity is 37.4%
#specifiity is 81.93%
#kinda similar to the knn
#nb is best model so far
#have to check probabilities 
predicted_prob <- predict(
  prune_tree,
  validation,
  type = "prob"
)
predicted_prob

prune_roc <- roc(
  validation$trynewjb_rev,
  predicted_prob[,2]
)

plot.roc(prune_roc)
auc(prune_roc)
#auc is .6906, nb still best model
#following steps of cutoff
tree_cutoff <- mean(train$trynewjb_rev == "1")

confusionMatrix(
  as.factor(ifelse(predicted_prob[,2] > tree_cutoff, "1", "0")),
  validation$trynewjb_rev,
  positive = "1"
)
#well it didnt change
#nb is strongest predictive model overall 

##PHASE SIX: VIZ ------
#lets do a job satisfaction and meaningful work plot because that was a good relationship
ggplot(gss_clean, aes(
  x = factor(wrkmeangfl_rev),
  y = satjob_rev
)) +
  geom_boxplot() +
  labs(
    title = "Job Satisfaction by Meaningful Work",
    x = "Meaningful Work",
    y = "Job Satisfaction"
  ) +
  theme_minimal()

#lets do job satisfaction and overwork
ggplot(
  subset(gss_clean, !is.na(overwork_rev)),
  aes(
    x = factor(overwork_rev),
    y = satjob_rev
  )) +
  geom_boxplot() +
  labs(
    title = "Job Satisfaction by Overwork",
    x = "Overwork",
    y = "Job Satisfaction"
  )

#okay tbh i dont like these. bit bland. lets add flavor and wow
meaning_t <- table(gss_clean$wrkmeangfl_rev, gss_clean$satjob_rev)
meaning_p <- prop.table(meaning_t, margin = 1) * 100
meaning_p
#lets cook up a stacked chart
#searched up how to move legend 
#source: https://stat.ethz.ch/R-manual/R-devel/library/graphics/html/legend.html 
barplot(
  t(meaning_p),
  beside = FALSE,
  col = c("#D95F59", "#E9A35B", "#82B8A1", "#287171"),
  main = "Job Satisfaction Increases with Meaningful Work",
  xlab = "Meaningful Work",
  ylab = "Percent of Workers",
)
#add legend 
legend("top",
       inset = c(0, -0.08),
       legend = c( "Not at all satisfied", "Not too satisfied", "Somewhat satisfied", "Very satisfied"),
       fill = c("#D95F59", "#E9A35B", "#82B8A1", "#287171"),
       horiz = TRUE,
       bty = "n",
       cex = 0.7,
       xpd = TRUE
)
#turnover viz now i like the above just need to fix legend
turnover_t <- table(gss_clean$trynewjb_rev)
#bruh i just deleted it but its in the console thankfully 
barplot(
  turnover_t,
  col = c("#82B8A1", "#D95F59"),
 main = "Over 40% of Workers Report Job-Search Intentions",
  xlab = "",
  ylab = "Number of Workers",
  names.arg = c("Not likely to seek a new job", "Likely to seek a new job")
  )

#going to do an odds ratio kind of viz, havent done before but i think that would be great for our report
#going to go from the multivariable log reg
odds_ratio <- c(0.7049, 1.3213, 0.6139, 1.1221)
names(odds_ratio) <- c("Trust", "Overwork", "Meaning", "Exhaustion")
barplot(
  odds_ratio, 
  col = c("#D95F59", "#E9A35B", "#82B8A1", "#287171"),
  main = "Workplace Factors and Job-Search Intentions",
  ylab = "Odds Ratio"
)
abline(h=1, lty = 2)
#dashed line at 1 represents no change in odds
#going to edit the pruned tree
prp(
  prune_tree,
  type = 1,
  extra = 1,
  under = TRUE,
  main = "Decision Tree for Job-Search Intentions",
  box.col = c("#82B8A1", "#D95F59")
)
#yea looks fire, christmas
#now doing the roc curve
plot.roc(
  nb_roc,
  col = c("#E9A35B"),
  lwd = 3,
  main = "Naive Bayes ROC Curve"
)
#yea i like it with orange 
#plotting the pca 
plot(
  prcomp(complete_pca, scale. = TRUE),
  col = c("#E9A35B"),
  lwd = 2,
  main = "PCA Scree Plot"
  )


summary(lm_multi)
summary(log_multi)
#for tables for appendix 
