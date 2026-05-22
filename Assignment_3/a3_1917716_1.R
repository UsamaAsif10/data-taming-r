library(tidyverse)
library(dplyr)
library(inspectdf)
library(moments)
library(caret)
library(dplyr)
library(tidymodels)
library(car)

##Setting my student number as ysn
ysn <- 1917716
##Checking which file would I choose, and it was 'division_0.csv'.
ysn%%4

#Q1
#Keep file in a data folder, as it was instructed.
filename <- './data/programs_0.csv'
#Reading the file using the read_csv command.
prog_raw <- read_csv(filename)
prog_raw
dim(prog_raw)
#The dimensions of our data sets are 36000 rows, and 6 columns
#3600\times 6

#Q2
#FError: Categorical Nominal: This is a column consisting 0 and 1s, used as labels for errors, with no ordering.
#LOC: Quantative Discrete: Lines of code in terms of 1000. This can't be negative or greater than 100000. (Integer)
#XP: Categorical Ordinal: It is categorized based on levels of experience.
#foosball: Categorical Nominal: This is a column consisting yes and no, used as labels for foosball tables, with no ordering.
#Partays: Categorical Ordinal: "None," "some," "many" have a natural order.
#B$+: Categorical Nominal: This is a column consisting yes and no, used as labels for bonuses, with no ordering.

#Q3
#Checking for NA
inspect_na(prog_raw)

#Renaming columns
prog_raw <- rename(prog_raw, f_error = FError)
prog_raw <- rename(prog_raw, loc = LOC)
prog_raw <- rename(prog_raw, xp = XP)
prog_raw <- rename(prog_raw, parties = Partays)
prog_raw <- rename(prog_raw, bonus = `B$+`)
prog_raw

#Changing the data types of my column according to their respective properties.
prog_raw$f_error <- as.factor(prog_raw$f_error)
prog_raw$xp <- as.factor(prog_raw$xp)
prog_raw$parties <- as.factor(prog_raw$parties)
prog_raw$foosball <- as.factor(prog_raw$foosball)
prog_raw$bonus <- as.factor(prog_raw$bonus)
prog_raw$loc <- as.numeric(as.character(prog_raw$loc))


#Changing "0, 1" to "yes, no" for f_error.
prog_raw$f_error <- fct_recode(prog_raw$f_error, yes = "1", no = "0")
prog_raw

#Removing rows where loc is negative or greater than 100000.
prog_raw <- filter(
  prog_raw, loc > 0 & loc <= 100000
)

prog_raw

#Removing rows where f_error is neither yes nor no.
prog_raw <- filter(
  prog_raw, f_error == "yes" | f_error == "no"
)

#Removing rows where foosball is neither yes nor no.
prog_raw <- filter(
  prog_raw, foosball == "yes" | foosball == "no"
)

#Removing rows where bonus is neither yes nor no.
prog_raw <- filter(
  prog_raw, bonus == "yes" | bonus == "no"
)

#Output 10 rows and dimensions.
prog_raw
dim(prog_raw)

#Q4
#Setting seed.
set.seed(ysn)
#Splitting the data in testing and training data set. We are instructed to use 25000 rows for training, so we did.
total_rows <- nrow(prog_raw)
train_prop <- 25000/total_rows
prog_split <- initial_split(prog_raw, prop = train_prop)
prog_train <- training(prog_split)
prog_test <- testing(prog_split)
prog_split

#Output 10 rows and dimensions.
prog_raw
dim(prog_raw)

#Q5
#Fitting a logistic model to our training dataset. Setting 'f_error' as the response variable and all others as predictors.
prog_lr <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ ., data = prog_train)
#Getting the summary for our logistic model.
summary(prog_lr$fit)

#Q6
#We know that if there is a one continous predictor and k categorical predictor with different levels, the total number of line is the product of the levels of k predictors.
#Here 'loc' is a continuous predictor and 'xp', 'foosball', 'parties', 'bonus' are the categorical predictors with different levels.
#Xp has 3 levels named 'minimal', 'moderate', and 'extensive'.
#foosball has 2 levels named 'yes', and ' no'.
#parties has 3 levels named 'none', 'some', and 'many'.
#bonus has 2 levels named 'yes', and 'no'.
total_lines = 3*2*3*2
total_lines
#So, the total lines are 36 in this model. Where continuous predictor determines the slope and each line corresponds to a different level of categorical predictor.

#Q7
#Fitting a new model with interaction terms this time
prog_lr_inter <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ .^2, data = prog_train)

#Using Anova() to find p-values.
Anova(prog_lr_inter$fit)

#Interaction terms meeting the given criteria of 90% significance level.
#loc:parties having p-value 6.368e-10.
#xp:bonus having p-value 8.225e-16.
#foosball:parties having p-value 0.02894.
#foosball:bonus having p-value 0.09274.
#parties:bonus having p-value 0.78431

#Q8
#(a)
#First exculde the foosball term from our model.
lr_backward <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ loc + xp + parties + bonus + 
        loc:xp + loc:parties + loc:bonus +
        xp:parties + xp:bonus + parties:bonus, data = prog_train)

#Using Anova() to find p-values.
Anova(lr_backward$fit)

#(b)
#Next, I will look for the largest p-values of interaction terms, and remove them one by one.
#First I found that the larest p-value is of loc:bonus.
lr_backward <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ loc + xp + parties + bonus + 
        loc:xp + loc:parties +
        xp:parties + xp:bonus + parties:bonus, data = prog_train)

#Using Anova() to find p-values.
Anova(lr_backward$fit)

#Now, the second largest p-value is of parties:bonus.
lr_backward <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ loc + xp + parties + bonus + 
        loc:xp + loc:parties +
        xp:parties + xp:bonus, data = prog_train)

#Using Anova() to find p-values.
Anova(lr_backward$fit)

#Now, the third largest p-value is of loc:xp.
lr_backward <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ loc + xp + parties + bonus+ loc:parties +
        xp:parties + xp:bonus, data = prog_train)

#Using Anova() to find p-values.
Anova(lr_backward$fit)

#Now, the fourth largest p-value is of xp:parties.
lr_backward <- logistic_reg(mode = 'classification') %>%
  set_engine('glm') %>%
  fit(f_error ~ loc + xp + parties + bonus+ loc:parties +
        xp:bonus, data = prog_train)

#Using Anova() to find p-values.
Anova(lr_backward$fit)

#(c)
#In my case, at this point, all the terms(individual and interaction) are significant, that means they are less than or eqial to 0.1, at 90% significant level.

#Q9
#loc:parties (Interaction Between Lines of Code and Number of Office Parties)
#This interaction term means that the productivity of a debugging team may depend on the amount of parties they do and the complexity of the given project.
#If teams working on a project with large number of lines of code and they party too much, then it is going to affect their productivity negatively, whereas teams with less-complex codes may have a positive effect of partying on their work, as it would help in team-building.

#xp:bonus (Interaction Between Experience Level and Bonus Status)
#This interaction term means that the chances of encountering a fatal error may depend on the relation between the experience level of the team and whether they recieve a bonus or not.
#We can say that entensively-experienced team leaders may not be as motivated for the bonuses as moderate-level and minimal-level ones because they are already been compensated fairly-well. So, absence of bonus might have a negative impact on the productivity of the team.

#Q10





