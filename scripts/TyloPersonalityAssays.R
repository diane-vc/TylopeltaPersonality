#################################
#### Novel Exploration Arena ####
#################################

library(tidyverse)
library(tidyr)

library(dplyr)
library(lme4)
library(lmerTest)

library(hms)
library(lubridate)

library(broom)
library(broom.mixed)
library(here)

source(here("scripts/function2.R"), chdir = TRUE)


#### Setup ####

# read data file and drop NAs
expl_raw <- read.csv("data/tylopelta_exploration.csv")
expl_raw <- expl_raw |> drop_na()

# convert to times
expl_raw$Time <- parse_date_time(expl_raw$Time, '%I:%M %p')
expl_raw$Date <- parse_date_time(expl_raw$Date, '%m:%d %Y')

expl_raw$DaysSinceJan1 <- yday(expl_raw$Date)
expl_raw$SecondsSinceMidnight <- hour(expl_raw$Time) * 3600 + minute(expl_raw$Time) * 60


# TODO ADD DATE
# Add Batch var as factor
expl_raw$Batch <- as.factor(substr(expl_raw$ID, 2, 2))



expl_raw$Trial.Start <- as_hms(expl_raw$Trial.Start)
expl_raw$Left.Initial.Quadrat <- as_hms(expl_raw$Left.Initial.Quadrat)


# convert to numerics
expl_raw$Temperature <- as.numeric(expl_raw$Temperature)
expl_raw$Relative.Humidity <- as.numeric(expl_raw$Relative.Humidity)

expl_raw$ID <- as.factor(expl_raw$ID)
expl_raw$Arena.. <- as.factor(expl_raw$Arena)

# TODO consider adding Trial.Num as a factor -> don't see temporal trends
expl_raw$Trial.Num <- as.factor(expl_raw$Trial.Num)

# calculate how long (in seconds) it took individual to leave initial quadrat
expl_raw$TimeToLeaveInitQuad <- expl_raw$Left.Initial.Quadrat - expl_raw$Trial.Start

#### Data Checking, Filtering, and Calculations ####

# filter out individuals who didn't complete all trials
num_expl_trials <- 3 # replace this with number of trials for this assay

expl <- expl_raw %>% 
  group_by(ID) %>% 
  filter(n() >= num_expl_trials) %>% 
  ungroup()

# sanity checks

#identify outliers
outliers <- expl |> identify_outliers(TimeToLeaveInitQuad)
outliers <- expl |> identify_outliers(Unique.Quadrats.Visited)
outliers <- expl |> identify_outliers(Quadrat.Transitions)
outliers <- expl |> identify_outliers(Walls.Visited)
outliers <- expl |> identify_outliers(Flight.Attempts)
outliers <- expl |> identify_outliers(Slips)

# check IDs for typos
id_check <- unique(expl$ID)
#view(id_check)

# should all return 0 rows

# time entered > trial start
expl[expl$Left.Initial.Quadrat < expl$Trial.Start,]

# check that time individual left initial quadrat < trial start + 15 min
expl[expl$Left.Initial.Quadrat > (expl$Trial.Start + 15*60),]

# standardize (z-transform) variables
expl$TimeToLeaveInitQuad <- (expl$TimeToLeaveInitQuad - mean(expl$TimeToLeaveInitQuad)) / sd(expl$TimeToLeaveInitQuad) 
expl$Unique.Quadrats.Visited <- (expl$Unique.Quadrats.Visited - mean(expl$Unique.Quadrats.Visited)) / sd(expl$Unique.Quadrats.Visited) 
expl$Quadrat.Transitions <- (expl$Quadrat.Transitions - mean(expl$Quadrat.Transitions)) / sd(expl$Quadrat.Transitions) 
expl$Walls.Visited <- (expl$Walls.Visited - mean(expl$Walls.Visited)) / sd(expl$Walls.Visited) 
expl$Flight.Attempts <- (expl$Flight.Attempts - mean(expl$Flight.Attempts)) / sd(expl$Flight.Attempts) 
expl$Slips <- (expl$Slips - mean(expl$Slips)) / sd(expl$Slips) 

#### Novel Exploration Arena Plots ####

# boxplots
expl |> ggplot(aes(x = Trial.Num, y = TimeToLeaveInitQuad, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Unique.Quadrats.Visited, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Quadrat.Transitions, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Walls.Visited, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Flight.Attempts, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Slips, group = Trial.Num)) + 
  geom_boxplot() +
  theme(legend.position="none")


# scatterplots

expl |> ggplot(aes(x = Trial.Num, y = TimeToLeaveInitQuad, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = TimeToLeaveInitQuad, group = ID)) +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Unique.Quadrats.Visited, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Unique.Quadrats.Visited, group = ID)) +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Quadrat.Transitions, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Quadrat.Transitions, group = ID)) +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Walls.Visited, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Walls.Visited, group = ID)) +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Flight.Attempts, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Flight.Attempts, group = ID)) +
  theme(legend.position="none")

expl |> ggplot(aes(x = Trial.Num, y = Slips, color = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Slips, group = ID)) +
  theme(legend.position="none")





expl |> ggplot(aes(x = TimeToLeaveInitQuad, y = Unique.Quadrats.Visited)) + 
  geom_point() +
  geom_smooth() 

expl |> ggplot(aes(x = TimeToLeaveInitQuad, y = Walls.Visited)) + 
  geom_point() +
  geom_smooth() 

expl |> ggplot(aes(x = TimeToLeaveInitQuad, y = Quadrat.Transitions)) + 
  geom_point() +
  geom_smooth() 

expl |> ggplot(aes(x = Quadrat.Transitions, y = Slips)) + 
  geom_point() +
  geom_smooth() 


#### PCA ####

expl_short <- data.frame(TimeToLeaveInitQuad = as.numeric(expl$TimeToLeaveInitQuad), 
                         UniqueQuadratsVisited = expl$Unique.Quadrats.Visited,
                         QuadratTransitions = expl$Quadrat.Transitions,
                         WallsVisited = expl$Walls.Visited,
                         Flights = expl$Flight.Attempts,
                         Slips = expl$Slips)

# PCA biplot
pca_expl <- princomp(expl_short, cor = TRUE, scores = TRUE)
summary(pca_expl)
biplot(pca_expl)


# TODO: PLOT COMP2 SCORES
# plot scores in histogram, without transformation
scores_pca_expl <- data.frame(pca_expl$scores)
hist(scores_pca_expl$Comp.1, xlab = "PC1", breaks = 20, main = "Novel Arena Assays")
hist(scores_pca_expl$Comp.2, xlab = "PC2", breaks = 20, main = "Novel Arena Assays")

qqnorm(scores_pca_expl$Comp.1, main = "Novel Arena PC1")
qqline(scores_pca_expl$Comp.1)

qqnorm(scores_pca_expl$Comp.2, main = "Novel Arena PC2")
qqline(scores_pca_expl$Comp.2)

# plot loadings
pr_pca_expl <- prcomp(expl_short, center = TRUE, scale. = TRUE)
plot(pr_pca_expl, type = "l")
summary(pr_pca_expl)
biplot(pr_pca_expl)


#### Novel Exploration Arena Repeatability Test ####
expl_wide <- bind_cols(expl, scores_pca_expl)

outliers <- expl_wide |> identify_outliers(Comp.1)
outliers <- expl_wide |> identify_outliers(Comp.2)

expl_wide |> ggplot(aes(x = ID, y = Comp.1)) + 
  geom_boxplot() +
  theme(legend.position="none")

# non-parametric bootstrap test for repeatability
expl_bootstr <- nonparboot(data = expl_wide,
                           x = "Comp.1",
                           grp = "ID",
                           nboot = 1000,
                           test = "F",
                           conf.level = 0.95,
                           seed = 183)

expl_bootstr$p.value
expl_bootstr$ci.effect.size
expl_bootstr$effect.size
# lmer modelling

lmer1_expl <- lmer(Comp.1 ~ Trial.Num + Relative.Humidity + Temperature + Arena + (1 | ID), data = expl_wide)
summary(lmer1_expl)
anova(lmer1_expl)
Anova(lmer1_expl)

ranova(lmer1_expl, reduce.terms = FALSE)
ranova(lmer1_expl, reduce.terms = TRUE)

# TODO 
# confidence intervals, finish cicada code, find R value!
# get single exploration behavior score -> fixed effect into model, 
## predictor variable for response variable (ie: signal jamming, courtship success)

# code time in seconds past midnight
# date: days since jan 1st
# correct temperature and relative humidity





#################################
####### Tonic Immobility ########
#################################

library(tidyverse)
library(tidyr)

library(dplyr)
library(lme4)
library(lmerTest)

library(hms)
library(lubridate)

library(car)

library(rstatix)
library(npboottprm)

library(here)

source(here("scripts/function2.R"), chdir = TRUE)

##########################
#### Tonic Immobility ####
##########################

#### Setup ####

# read data file and drop NAs
tonic_raw <- read.csv("data/tylopelta_tonic_immobility.csv")
tonic_raw <- tonic_raw |> drop_na()

# convert to times
tonic_raw$Time <- parse_date_time(tonic_raw$Time, '%I:%M %p')
#tonic_raw$Date <- parse_date_time(tonic_raw$Date, '%m:%d %Y')
tonic_raw$Date <- dmy(tonic_raw$Date)
tonic_raw$DaysSinceJan1 <- yday(tonic_raw$Date) - 1

#hour(tonic_raw$Time) # Extracts the hour (10)
#minute(tonic_raw$Time) # Extracts the minute (45)
#second(tonic_raw$Time) # Extracts the second (30)
#tonic_raw$Time <- format(tonic_raw$Time, format = "%H:%M:%S")

# Add Batch as factor
tonic_raw$Batch <- as.factor(substr(tonic_raw$ID, 2, 2))

tonic_raw$Trial.Start <- as_hms(tonic_raw$Trial.Start)
tonic_raw$Time.Entered <- as_hms(tonic_raw$Time.Entered)
tonic_raw$Time.Exited <- as_hms(tonic_raw$Time.Exited)

# convert to numerics
tonic_raw$Temperature <- as.numeric(tonic_raw$Temperature)
tonic_raw$Relative.Humidity <- as.numeric(tonic_raw$Relative.Humidity)

tonic_raw$ID <- as.factor(tonic_raw$ID)

tonic_raw$Trial.Num <- as.factor(tonic_raw$Trial.Num)


#### Data Checking, Filtering, and Calculations ####

# filter out individuals who didn't complete all trials
num_tonic_trials <- 4 # replace this with number of trials for this assay

tonic <- tonic_raw %>% 
  group_by(ID) %>% 
  filter(n()>= num_tonic_trials) %>% 
  ungroup()


# calculate time spent in tonic immobility
tonic$LatencyToFreeze <- as.numeric(tonic$Time.Entered - tonic$Trial.Start)
tonic$TimeFrozen <- as.numeric(tonic$Time.Exited - tonic$Time.Entered)

# sanity checks

# todo: check IDs for typos


# should all return 0 rows

# time entered > trial start
tonic[tonic$Time.Entered < tonic$Trial.Start,]

# time exited < trial start + 5 min
tonic[tonic$Time.Exited > (tonic$Trial.Start + 5*60),]

# time frozen > 3s  & < 5 min
#tonic[tonic$TimeFrozen < 3,]
#tonic[tonic$TimeFrozen > 5*60,]

# standardize (z-transform) variables
#tonic$LatencyToFreeze <- (tonic$LatencyToFreeze - mean(tonic$LatencyToFreeze)) / sd(tonic$LatencyToFreeze) 
#tonic$TimeFrozen <- (tonic$TimeFrozen - mean(tonic$TimeFrozen)) / sd(tonic$TimeFrozen)
#tonic$Interventions <- (tonic$Interventions - mean(tonic$Interventions)) / sd(tonic$Interventions) 

#### Tonic Immobility Plots ####

# boxplots
tonic |> ggplot(aes(x = Trial.Num, y = TimeFrozen)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = ID, y = TimeFrozen)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = ID, y = Interventions)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Trial.Num, y = LatencyToFreeze)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Trial.Num, y = Interventions)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Batch, y = TimeFrozen)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Batch, y = LatencyToFreeze)) + 
  geom_boxplot() +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Batch, y = Interventions)) + 
  geom_boxplot() +
  theme(legend.position="none")

#geom_point() + 
#geom_line() +
#theme(legend.position="none")

#todo find composite variable that incorporates interventions and time frozen
# scatter plots

#tonic[tonic$Batch == "2",] 
tonic |> ggplot(aes(x = Trial.Num, y = TimeFrozen, colour = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = TimeFrozen, group = ID)) +
  
  theme(legend.position="none")

tonic |> ggplot(aes(x = Trial.Num, y = Interventions, colour = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = Interventions, group = ID)) +
  facet_wrap(.~Batch) +
  theme(legend.position="none")

tonic |> ggplot(aes(x = Trial.Num, y = LatencyToFreeze, colour = ID)) + 
  geom_point() + 
  geom_line(aes(x = Trial.Num, y = LatencyToFreeze, group = ID)) +
  facet_wrap(.~Batch) +
  theme(legend.position="none")

# !!!!!!!!todo: run stats on interventions vs trial by ID
# talk to allison: consider removing latency to freeze from analysis -> performance vs motivation
# correlated with interventions -> stubbornness to go into TM, mostly uncorrelated with time in TM
tonic |> ggplot(aes(x = Interventions, y = LatencyToFreeze)) + 
  geom_point() +
  geom_smooth() 


# THIS ONE GIVES A WARNING
tonic |> ggplot(aes(x = Interventions, y = TimeFrozen)) + 
  geom_point() +
  geom_smooth() 

#### PCA ####

tonic_short <- data.frame(LatencyToFreeze = as.numeric(tonic$LatencyToFreeze), 
                          TimeFrozen = as.numeric(tonic$TimeFrozen),
                          Interventions = tonic$Interventions)

# PCA biplot
pca_tonic <- princomp(tonic_short, cor = TRUE, scores = TRUE)
summary(pca_tonic)
biplot(pca_tonic)

# plot scores in histogram, without transformation
scores_pca_tonic <- data.frame(pca_tonic$scores)
hist(scores_pca_tonic$Comp.1, xlab = "PC1", breaks = 20, main = "Tonic Immobility Assays")
hist(scores_pca_tonic$Comp.2, xlab = "PC2", breaks = 20, main = "Tonic Immobility Assays")

qqnorm(scores_pca_tonic$Comp.1, main = "Tonic Immobility PC1")
qqline(scores_pca_tonic$Comp.1)

qqnorm(scores_pca_tonic$Comp.2, main = "Tonic Immobility PC2")
qqline(scores_pca_tonic$Comp.2)

# plot loadings
pr_pca_tonic <- prcomp(tonic_short, center = TRUE, scale. = TRUE)
pr_pca_tonic
plot(pr_pca_tonic, type = "l")
summary(pr_pca_tonic)
biplot(pr_pca_tonic)


#### Tonic Immobility Repeatability Test ####
tonic_wide <- bind_cols(tonic, scores_pca_tonic)

tonic_wide |> ggplot(aes(x = ID, y = Comp.1)) + 
  geom_boxplot() +
  theme(legend.position="none")

# non-parametric bootstrap test for repeatability
tonic_bootstr <- nonparboot(data = tonic_wide,
                            x = "Comp.1",
                            grp = "ID",
                            nboot = 1000,
                            test = "F",
                            conf.level = 0.95,
                            seed = 183)

tonic_bootstr$p.value
tonic_bootstr$ci.effect.size



# lmer modelling

lmer1_tonic <- lmer(Comp.1 ~ Trial.Num + Relative.Humidity + Temperature +  (1 | ID), data = tonic_wide)
summary(lmer1_tonic)
anova(lmer1_tonic)
Anova(lmer1_tonic)

ranova(lmer1_tonic, reduce.terms = FALSE)
ranova(lmer1_tonic, reduce.terms = TRUE)

#new_restm <- nonpara_boot2(model = lmer1_tonic, bootN = 1000)
