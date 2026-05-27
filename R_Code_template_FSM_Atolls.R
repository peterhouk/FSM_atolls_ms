################################################################
# Analysis code accompanying Houk et al. FSM Atolls manuscript #
# ##############################################################

# set my working directory to wherever this file is located
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))

# load libraries used here
library(readr)
library(reshape2) # takes data from long to wide format
library(ggplot2) # for graphing
library(readxl)
library(plotrix) # for SE
library(dplyr) # for doing advanced pivot tables
library(data.table)
library(tidytext)
library(corrplot)
library(ellipse)
library(lme4)
library(margins)

# load data
SI_Data_1 <- read_excel("SI Data 1.xlsx")
#View(SI_Data_1)
d<-SI_Data_1

# standardize all independent variables and make positive
d[, 6:20] <- (scale(d[, 6:20])+2)

######################################
###### correlation of predictors #####
######################################

# subset independent variables
cor.table <- cor(d[,6:20], use="pairwise.complete.obs")

# create corrplot
colfunc <- colorRampPalette(c("#CC0000", "white", "#3366CC"))

corrplot.mixed(cor.table, lower = "circle", upper = "number", tl.pos = "lt", tl.col = "black", tl.cex = 0.9, number.cex = 0.7, diag = "n")

# take note of highly correlated predictors in a few instances, note in manuscript results if they appear in model ever

########################################
#### next check dependent normality ####
########################################

# dependent variable normal distribution?
hist(d$fish_score)
shapiro.test(d$fish_score)

#############################
##### Inner reef model ######
#############################

d.inner<-subset(d, reeftype=="Inner")

# start model building by first considering human stress variables

M1<-lm(fish_score~pop.reef+dist.near.land+dist.main.human + human.pop, data=d.inner)
summary(M1)

# drop non significant
M2<-lm(fish_score~pop.reef+dist.near.land+dist.main.human, data=d.inner)
summary(M2)

# test log fits
M3<-lm(fish_score~log(pop.reef)+log(dist.near.land) + log(dist.main.human), data=d.inner)
summary(M3)

# compare
AIC(M1, M2, M3)

# residuals for M2 with lowest AIC and fewest terms
#plot(M2)
hist(resid(M2))
shapiro.test(resid(M2))

###################################
#### add environmental factors ####
###################################

# add environmental factors
M4<-lm(fish_score~pop.reef+dist.main.human + dist.near.land + wave_energy + reef.area, data=d.inner)
summary(M4)

# reduce model terms that are significant
M5<-lm(fish_score~pop.reef+dist.main.human + reef.area, data=d.inner)
summary(M5)

# compare
AIC(M4, M5)

# residuals for M5 with lowest AIC and fewest terms
#plot(M5)
hist(resid(M5))
shapiro.test(resid(M5))

#########################################
###### add climate variables ############
#########################################

# note high correlations between heat stress above 8 DHW and above 4 DHW - keep only one

# DHW 8

M6<-lm(fish_score~pop.reef+dist.main.human + reef.area + cum.dhw.8 + days.since.8, data=d.inner)
summary(M6)

# Examing potential synergy of climate stress variables one at time

M7<-lm(fish_score~pop.reef*cum.dhw.8 + dist.main.human + reef.area, data=d.inner)
summary(M7)

M8<-lm(fish_score~pop.reef + dist.main.human*cum.dhw.8 + reef.area, data=d.inner)
summary(M8)

M9<-lm(fish_score~pop.reef + dist.main.human + reef.area*cum.dhw.8, data=d.inner)
summary(M9)

M10<-lm(fish_score~pop.reef*days.since.8 + dist.main.human + reef.area, data=d.inner)
summary(M10)

M11<-lm(fish_score~pop.reef + dist.main.human*days.since.8 + reef.area, data=d.inner)
summary(M11)

M12<-lm(fish_score~pop.reef + dist.main.human + reef.area*days.since.8, data=d.inner)
summary(M12)

# compare models
AIC(M6, M7, M8, M9, M10, M11, M12)

# residuals for M7 with lowest AIC and fewest terms
#plot(M7)
hist(resid(M7))
shapiro.test(resid(M7))

# Test the best fit model with DHW 4 versus DHW 8
M13<-lm(fish_score~pop.reef*cum.dhw.4 + dist.main.human + reef.area, data=d.inner)
summary(M13)

# compare DHW 4 versus DHW 8
AIC(M7, M13)

# residuals for M13 with lowest AIC and fewest terms
#plot(M13)
hist(resid(M13))
shapiro.test(resid(M13))

######## Last examine the potential for LMER versus LM
M14<-lmer(fish_score~pop.reef*cum.dhw.4 + dist.main.human + reef.area + (1|island), data=d.inner)

# mixed effect with random term from island not warrented

M.inner.fish.final<-M13
summary(M13)

# note this matches table S1, raw model outputs


# Finally, for Figure 3 we can make partial plots to summarize each term
# partial plots using library margins

margins(M.inner.fish.final)

# note these values match Figure 3 - fish condition for inner reefs, or top left box

# this process was repeated for other reeftypes and variables