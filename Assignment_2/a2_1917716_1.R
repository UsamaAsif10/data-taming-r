##Required packages are imported
library(tidyverse)
library(dplyr)
library(inspectdf)
library(moments)
library(caret)
library(dplyr)

##Setting my student number as ysn
ysn <- 1917716
##Checking which file would I choose, and it was 'division_0.csv'.
ysn%%4

#Q1
#Keep file in a data folder, as it was instructed.
filename <- './data/division_0.csv'
#Reading the file using the read_csv command.
div_raw <- read_csv(filename)
div_raw
dim(div_raw)
#The dimensions of our data sets are 1200 rows, and 4 columns
#1200\times 4

#Q2
#Setting the seed.
set.seed(ysn)
#Here we did random sampling without replacement.
div <- sample_n(div_raw, nrow(div_raw), replace = FALSE)
#Output the first 10 rows.
div

#Q3
#Creating a new column 'ROWS' with the row numbers.
div <- mutate(div, ROWS = 1:1200)
#Relocating the newly made column to the far left of the dataset.
div <- relocate(div, ROWS, .before = PID)
#Output the first 10 rows to check
div

#Q4

#Here we have checked for duplicates in each column except for ROWS, as we know it is a distinct column.
duplicates <- duplicated(select(div, -ROWS))
#Removing any duplicate column
div <- div[!duplicates, ]

#Here we are have found an impossible value and removed it.
filter(div, PID == 'A66416')
div <- filter(div, PID != 'A66416')

#Removing non-numeric values in LOC
filter(div, PID == "A98477")
div <- mutate(div,LOC = ifelse(LOC == "25, 218", 25218, LOC))

#Removing non-numeric values in Debug Time, and changing it into the correct value.
filter(div, PID == 'A47676')
# Fix: convert string directly instead of fct_recode (requires factor)
div$`Debug Time`[div$`Debug Time` == "seventy one hours and 48 minutes"] <- "71 hours and 48 minutes"

#Checking and removing rows where `Bugs REM` are negative, or more than 3000 as it can't exceed 3000.
#Correcting three hundred and fifty nine first into numeric 359.
filter(div, PID == 'A76759')
div <- mutate(div, 
              `Bugs REM` = str_replace_all(`Bugs REM`, 'three hundred and fifty nine', '359'))
#Checking for any non-numeric value in LOC
non_numeric_loc <- div[is.na(as.numeric(div$LOC)), ]
non_numeric_loc

#Removing rows where the LOC is negative, or greater than 80000 as it is given that it can't exceed it.
div <- filter(
  div, as.numeric(LOC) > 0 & as.numeric(LOC) <= 80000
)

#Checking for non-numeric value in Debug Time in both hours and minutes.
non_numeric_debug <- div[
  is.na(as.numeric(str_match(div$`Debug Time`, '(\\d+) hours')[,2]))
, ]
non_numeric_debug <- div[
  is.na(as.numeric(str_match(div$`Debug Time`, '(\\d+)\\ minutes')[, 2]))
, ]
non_numeric_debug

#Removing rows where time is negative, or more than 672 hours(28 x 24 = 672), or more than 59 minutes.
#We will check hours and mins separately.
#Removing for hours.
div <- filter(
  div, 0 < as.numeric(str_match(`Debug Time`, '(\\d+) hours')[, 2]) &
    as.numeric(str_match(`Debug Time`, '(\\d+) hours')[, 2]) <= 672
)

#Removing for mins.
div <- filter(
  div, 0 < as.numeric(str_match(`Debug Time`, '(\\d+) minutes')[, 2]) &
    as.numeric(str_match(`Debug Time`, '(\\d+) minutes')[, 2]) <= 59
)

#Removing impossible values in `Bugs REM`. As Bugs can't be less than 0 and more than 3000 according to given condition.
div <- filter(
  div, 0 < as.numeric(`Bugs REM`) & as.numeric(`Bugs REM`) <= 3000
)

#Output the first 10 rows.
print(div, n = 10)

#Q5
#Creating DB_HRS column containing time in hours extracted from Debug Time.
div <- div %>%
  mutate(DB_HRS = as.numeric(str_match(`Debug Time`, '(\\d+)\\ hours')[,2]))

#Creating DB_MINS column containing time in hours extracted from Debug Time.
div <- div %>%
  mutate(DB_MINS = as.numeric(str_match(`Debug Time`, '(\\d+)\\ minutes')[,2]))
#Display th 10 rows of data
div <- relocate(div, DB_HRS, .before = DB_MINS)
div <- mutate(div, `Debug Time` = NULL)
print(div, n = 10)

#Q6
#rows: categorical ordinal : This column provides an order to the dataset that's why it is categorcial ordinal.
#pid: categorical nominal : This a distinct column containing alphanumeric identifactions.
#loc: quantative discrete : Lines of code in terms of 1000. This can't be negative or greater than 80000. (Integer)
#bugs_rem: quantative discrete : Bugs remaining in the code. This can't be negative or greater than 3000. (Integer)
#db_hrs: quantative discrete : Debugging time given in hours, rounded off to integers. (Integer)
#db_mins: quantative discrete : Debugging time given in minutes, rounded off to integers. (Integer)

#Q7
#Renaming the coloumn names according to snake case.
div <- rename(div,
              rows = ROWS,
              pid = PID,
              loc = LOC,
              bugs_rem = `Bugs REM`,
              db_hrs = DB_HRS,
              db_mins = DB_MINS)
div

#Changing the data types of my column according to their respective properties.
div$rows <- as.ordered(div$rows)
div$pid <- as.factor(div$pid)
div$loc <- as.integer(div$loc)
div$bugs_rem <- as.integer(div$bugs_rem)
div$db_hrs <- as.integer(div$db_hrs)
div$db_mins <- as.integer(div$db_mins)

#Checking for NA.
inspect_na(div)

#display first 10 line and dimension of my dataset.
div

dim(div)
#The dimensions of my data set are 1188 into 6.

#Q8
#Setting seed according to ysn.
set.seed(ysn)
#Sample of 700 random rows.
div_sample <- sample_n(div, 700, replace = FALSE)
#Arranging on the basis of column named rows.
div_sample <- arrange(div_sample, `rows`)
#Display the first 10 rows.
div_sample
#Dimensions of my dataset.
dim(div_sample)

#Q9
#Creating new columns `db_totalh`, `db_totalm`, `time_per_loc` and `bugs_per_loc`
div_sample <- div_sample %>%
  mutate(db_totalh = db_hrs + (db_mins/60),
         db_totalm = db_mins + (db_hrs * 60),
         time_per_loc = (db_totalm / (loc/1000)),
         bugs_per_loc = (bugs_rem / (loc/1000))
)
#Removing columns `db_hrs` and `db_mins`
div_sample <- mutate(div_sample, db_hrs = NULL)
div_sample <- mutate(div_sample, db_mins = NULL)
#Display 10 rows.
div_sample

#(b)
#db_totalh : Quantative Continuous : A continuous quantitative measure of time in hours, ranging from 0 to 672, must be numeric.
#db_totalm : Quantative Discrete : A discrete quantitative measure of total time in minutes, derived from rounding hours and minutes to the nearest integer, must be numeric.
#time_per_loc : Quantative Continuous : A continuous quantitative measure of average time spent debugging 1,000 lines of code in minutes, must be numeric and non-negative.
#bugs_per_loc : Quantative Continuous : A continuous quantitative measure of the remaining bugs per 1,000 lines of code, must be numeric and non-negative.

#Q10
#(a)
stats <- inspect_num(div_sample)
stats
#Median debugging time
median_debugging_time <- stats[stats$col_name == 'time_per_loc',]$median
median_debugging_time_round <- round(median_debugging_time, 2)
median_debugging_time_round

#Inter Quatrtile Range of the number of remaining bugs.
iqr_remaining_bug <- IQR(div_sample$bugs_per_loc)
iqr_remaining_bug_round <- signif(iqr_remaining_bug, 3)
iqr_remaining_bug_round

#Program ID and Number of lines of code.
longest_program <- filter(div_sample, `loc` == max(`loc`, na.rm = TRUE))
pid_longest_program <- longest_program$pid
loc_longest_program <- longest_program$loc
pid_longest_program
loc_longest_program

#Q11

#Histogram
ggplot(div_sample, aes(x = bugs_per_loc)) +
  geom_histogram(bins = 40, color = "blue") +
  labs(title = "Histogram of bugs per 1000 loc")

#Right-skewed histogram
skewness_bugs_per_loc <- skewness(div_sample$bugs_per_loc)
skewness_bugs_per_loc


#Q12
#(a)Plotting Scatterplot
ggplot(div_sample, aes(x = time_per_loc, y = bugs_per_loc)) +
  geom_point() +
  geom_smooth(method = 'lm') +
  labs(title = 'Scatter plot of bugs per loc against time per loc',
       x = 'Time per loc',
       y = 'Bugs per loc')

# In the scatterplot above, time_per_loc serves as the independent variable on the horizontal axis, as the time spent debugging could impact the number of remaining bugs.

#(b)
#It doesn't looks like there is any kind of linear relationship between the two. We can see outliers above and below the blue line.

#Q13
#(a)Box-Cox Transformation
boxcox_model <- BoxCoxTrans(x = div_sample$bugs_per_loc, lambda = seq(-5, 5, 0.1))
boxcox_model

boxcox_model_lambda <- boxcox_model$lambda
boxcox_model_lambda

#Value of Lambda is -1.4

#(b)Creating a new column named tf_bugs
div_sample <- mutate(div_sample, tf_bugs = predict(boxcox_model, div_sample$bugs_per_loc))
div_sample
dim(div_sample)

#Q14 Scatterplot
ggplot(div_sample, aes(x = time_per_loc, y = tf_bugs)) +
  geom_point() +
  geom_smooth(method = 'lm') +
  labs(title = 'Scatter plot of transformed data',
       x = 'Time per loc',
       y = 'Transformed bugs')
# Histogram
ggplot(div_sample, aes(x = tf_bugs)) +
  geom_histogram(bins = 40, color = "blue") +
  labs(title = 'Histogram of transformed data')

transformed_data_skewness <- skewness(div_sample$tf_bugs)
transformed_data_skewness

# The transformed scatterplot shows a more linear relationship with points closely following the best fit line, while the transformed histogram displays a more symmetric distribution and reduced skewness of about -0.051. It means it is left skewed, but looks a lot more like normally distributed one.

#Q15 
#(a)
# This is the General form of Linear Model: y = β0 + β1 * x + ε
#**y** is the response varaible of our Linear model.
#**β0** is the intercept that the model yields.
#**β1** is the slope by which the response varaible changes.
#**x** is the Predictor variable of our Linear model.
#**ε** is the Noise of our linear model.

#(b)Linear Model
lm_model <- lm(tf_bugs ~ time_per_loc, data = div_sample)
#Summary statistics
summary(lm_model)
# The intercept of this model is 0.7127 which is β0, and the slope is -0.000067 which is β1.

#This can be written as :
#y = 2.47 + -0.00028 * x + ε
#where y is tf_bugs and x represents time_per_loc.


#Q16 
ggplot(div_sample, aes(x = time_per_loc, y = tf_bugs)) +
  geom_point() +
  geom_smooth(method = "lm") +
  labs(x = "Time per loc", y = "Transformed Bugs per loc",
       title = "Linearity Check")

#Linearity assumption : In a residuals vs fitted linearity plot, we can see a slight upward curve in the middle. Overall, this random scatterplot proves that linearity is satisfied.
plot(lm_model, which = 1)

#Homoscedacity assumption : Homoscedasticity is only satisfied when it doesn't increases from left to right. But, here we can see that there is an increase from left to right so that means it isn't satisfied.
plot(lm_model, which = 3)

#Normality assumption : This assumption is satisfied as the data is along the Q-Q residual line mostly. Data after points (-1.5, 1.5) is deviated from the line, but by not much.
plot(lm_model, which = 2)

#Independence assumption : By looking at the dataset we know that there are some variable that will influence other. If we see greater bugs per loc('bugs_per_loc') that means it is going to take more time to sort those bugs out. Consequently, greater time per loc('time_per_loc'). So, we can say that this assumption is not satisfied.

#Q17
#(a)
# Median debugging time (per 1000 lines of code) in minutes
median_time <- median(div_sample$time_per_loc)

# Prediction for the median time
predict_median <- predict(lm_model, tibble(time_per_loc = median_time), 
                          interval = "confidence", level = 0.98)

#Converting to the original value here
predict_median_transformed <- (boxcox_model$lambda * predict_median[,"fit"] + 1)^(1/boxcox_model$lambda)
#Calculating mean debugging time
predict_median_transformed

#(b)
# Total debug time in minutes for the new project. We know that there are 28 days in 4 weeks, and 24 hours in a day and each hour containuing 60 mins.
debug_time_new <- 28 * 24 * 60
#We also know that the total 80000 lines of code is a unit of 1000.
time_per_loc_new <- debug_time_new / 80

#Total debugging time in minutes is 40,320.
#Total time per 1000 lines of code is 504.

# Prediction for the new project
predict_new <- predict(lm_model, tibble(time_per_loc = time_per_loc_new), 
                       interval = "prediction", level = 0.98)
predict_new_transformed <- (boxcox_model$lambda * predict_new[,"fit"] + 1)^(1/boxcox_model$lambda)
predict_new_transformed

#Q18
## Findings and Conclusions
# The main aim of this report was to understand the connection between debugging time and the quantity of problemspaper. The main conclusions are as follows:
### 1. Debugging Time and Bugs
# We found a strong correlation between the amount of time spent debugging lines of code and the number of defects still present per lines of code through exploratory data analysis and the modeling that followed. According to our data, the number of remaining defects often reduces as debugging time increases. The decrease is not exactly linear, though, suggesting that there may be a limit to how much problem reduction can be achieved by extending debugging time.
### 2. Predictive Model and Transformation
# Based on the debugging time per 1000 lines of code, we used a linear regression model to forecast the amount of problems that would still exist. Nevertheless, a Box-Cox transformation was applied to the response variable in order to satisfy the model assumptions and lessen skewness, which enhanced the data's normality and the relationship's linearity.
# In order to make predictions and compute confidence intervals, the final model offered an estimated link between debugging time and remaining bugs.
### 3. Company's intial queries
- **Forecast for the Upcoming Project**: We calculated how many defects would remain after four weeks of debugging for the company's 'next' project, which has '80,000' lines of code. We could determine if the company would likely reach their goal of keeping bugs below '3,000' based on our projections and the intervals.
