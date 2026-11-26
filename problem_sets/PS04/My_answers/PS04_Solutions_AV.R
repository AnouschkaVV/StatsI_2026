#####################
# load libraries
# set wd
# clear global .envir
#####################

# remove objects
rm(list=ls())

# detach all libraries
detachAllPackages <- function() {
  basic.packages <- c("package:stats", "package:graphics", "package:grDevices", "package:utils", "package:datasets", "package:methods", "package:base")
  package.list <- search()[ifelse(unlist(gregexpr("package:", search()))==1, TRUE, FALSE)]
  package.list <- setdiff(package.list, basic.packages)
  if (length(package.list)>0)  for (package in package.list) detach(package,  character.only=TRUE)
}
detachAllPackages()

# load libraries
pkgTest <- function(pkg){
  new.pkg <- pkg[!(pkg %in% installed.packages()[,  "Package"])]
  if (length(new.pkg)) 
    install.packages(new.pkg,  dependencies = TRUE)
  sapply(pkg,  require,  character.only = TRUE)
}

# here is where you load any necessary packages
# ex: stringr
lapply(c("car"),  pkgTest)

install.packages("car")
library(car)
data(Prestige)
help(Prestige)

# set wd for current folder
setwd("/Users/anouschkaverdon/Desktop/StatsI_2026/problem_sets/PS04/My_answers")

#QUESTION 1

#(a) Create a new variable "professional" by recoding the variable "type" so
#that professionals are coded as 1 and blue and white collar workers are
#coded as 0.

Prestige$professional <- ifelse(Prestige$type == "prof", 1, 0)

#check dummy variable
table(Prestige$type, Prestige$professional, useNA = "ifany")



#(b) Run a linear model with "prestige" as an outcome and "income", 
#"professional", and the interaction of the two as predictors.

model <- lm(prestige ~ income * professional, data = Prestige)
model
summary(model)



#(c) Write the prediction equation based on the result.
#y-intercept = 21.142
#beta 1 = 0.003171
#beta 2 = 37.781
#beta 3 = -0.002326

#prestige = 21.14 + 0.0032(income) + 37.78(prof) - 0.0023(income * prof)



#(d) Interpret the coefficient for "income".

#The coefficient for "income" is 0.003171. This means that, for blue and 
#white collar workers (i.e., prof = 0), each additional dollar of income
#associates to an average increase of 0.00317 (to 3 s.f.) points in 
#prestige score.



#(e) Interpret the coefficient for "professional".

#The coefficient for "professional" is 37.781280. This means that, when
#income is equal to 0, professionals (i.e., prof = 1) have a predicted
#prestige score that is 37.8 (to 3 s.f.) points higher on average than
#blue and white collar workers.



#(f) What is the effect of a $1000 increase in income on prestige score
#for professional occupations? In other words, we are interested in the
#marginal effect of income when the variable "professional" takes the
#value of 1. Calculate the change in y associated with a $1000 increase
#in income based on your answer for (c).

#set prof = 1:
#prestige = 21.14 + 0.0032(income) + 37.78(1) - 0.0023(income * 1)
#prestige = 21.14 + 0.0032(income) + 37.78 - 0.0023(income)
#prestige = 58.92 + 0.000845(income)

#change in prestige for $1000 increase in income:
#delta_prestige = [58.92 + 0.000845(income + 1000)] - [58.92 +0.000845(income)]
#delta_prestige = 0.000845(1000)
#delta_prestige = 0.845



#(g) What is the effect of changing one's occupations from non-professional
#to professional when her income is $6000? We are interested in the marginal
#effect of professional jobs when the variable "income" takes the value of 
#6000. Calculate the change in y based on your answer for (c).

#"BEFORE" (i.e., prof = 0)
#set income = 6000
#prestige = 21.14 + 0.0032(income) + 37.78(prof) - 0.0023(income * prof)
#prestige = 21.14 + 0.0032(6000) + 37.78(0) - 0.0023(6000 * 0)
#prestige = 40.168259

#"AFTER" (i.e., prof = 1)
#set income = 6000
#prestige = 21.14 + 0.0032(income) + 37.78(prof) - 0.0023(income * prof)
#prestige = 21.14 + 0.0032(6000) + 37.78(1) - 0.0023(6000 * 1)
#prestige = 21.14 + 19.026 + 37.78 - 13.956
#prestige = 63.9

#change = AFTER - BEFORE
#delta_prestige = 63.9 - 40.16
#delta_prestige = 23.801



#QUESTION 2

#(a) Use the results from a linear regression to determine whether having
#these yard signs in a precinct affects vote share (e.g., conduct a hypothesis
#test with alpha = 0.05).

#null hypothesis: signs have no effect on vote share, beta = 0
#alternative hypothesis: signs effect vote share, beta != 0

#beta hat = 0.042
#SE = 0.016
#df = 131 - 2 - 1 (two independent variables)
#df = 128

#calculate test statistic using formula: (beta[hat] - beta[sub0]) / SE
#(0.042 - 0) / 0.016
#2.625

#critical value
qt(0.975, df = 128)

#2.625 > 1.979, therefore we reject the null hypothesis. This means that there
#is statistically significant evidence that the lawn signs effect vote share -
#specifically, they increase Ken Cuccinelli's vote share by an estimated 4.2%,
#holding adjacency constant.



#(b) Use the results to determine whether being next to precincts with these
#yard signs affects vote share (e.g., conduct a hypothesis test with alpha = 0.05).

#null hypothesis: adjacent to signs have no effect on vote share, beta = 0
#alternative hypothesis: adjacent to signs effect vote share, beta != 0

#beta hat = 0.042
#SE = 0.013
#df = 128

#calculate test statistic using formula: (beta[hat] - beta[sub0]) / SE
#(0.042 - 0) / 0.013
#3.231


#critical value = 1.978671

#3.231 > 1.979, therefore we reject the null hypothesis. This means that there
#is statistically significant evidence that precincts adjacent to those with the
#lawn signs are affected by the signs. There is an estimated 4.2% increase in 
#Ken Cuccinelli's vote share in adjacent precincts, holding direct sign 
#assignment constant.



#(c) Interpret the coefficient for the constant term substantively.

#The coefficient for the constant term is 0.302. This means that in precincts
#that were neither assigned lawn signs nor adjacent to precincts with lawn signs,
#Ken Cuccinelli's predicted vote share is 30.2%.



#(d) Evaluate the model fit for this regression. What does this tell us about
#the importance of yard signs versus other factors that are not modeled?

#From the regression table, I can see that R^2 = 0.094. This is a rather low
#overall model fit, suggesting that lawn signs and adjacency only account for
#9.4% of the variation in Cuccinelli's vote share across the different precincts;
#whilst 90.6% of the variation can be explained by other factors that are not
#included in the model. These external factors could include voter demographics
#such as age or gender, or may include income or other forms of advertising.



