#I downloaded the file according to DS and read it in R, after installing 'tidyverse'.
#I have created a new directory to save 'England.csv' file in it.
#Now I will convert it to tibble.
library(tidyverse)
library(dplyr)
library(ggplot2)
#1
#I couldn't run read_csv command which we have learned so that's why I used read.csv.
England <- read.csv('England.csv')
england <- tibble(England)
england
#2
#I used 'dim' to get the dimension of data, but it's also visible on top of tibble.
dim(england)
# The dimension of this tibble is '57x8'.
#3 
#I have set the seed as my ysn, and used it using sample_n on our tibble.
set.seed(1917716)
sample_ysn <- sample_n(england, 10)
sample_ysn
#4
#First I added a column using 'mutate'.
#I relocated it to left using 'relocate', and output the first 10 rows.
tibble_4 <- mutate(england, Rows = 1:57)
tibble_4 <- relocate(tibble_4, 'Rows', .before = Player)
head(tibble_4, 10)
#5
#I used the 'duplicate' to check for any duplicate in my mutated tibble.
#I used tolower command, so that the 'RightHanded' column becomes lowercase.
#I tried to find test row using numeric column names but it gave me the numeric error.
#I observed a typo 'Y', to remove that I used filter command and merged only 'yes', and 'no' in the RightHanded Column. It also removed the test row.
#I changed the column name by removing X from each one of them.
duplicated(tibble_4)
tibble_4$RightHanded <- tolower(tibble_4$RightHanded)
tibble_filter <- tibble_4 %>% filter(RightHanded == 'no' | RightHanded == 'yes')
tibble_filter <- rename(tibble_filter, '2000' = 'X2000')
tibble_filter <- rename(tibble_filter, '2001' = 'X2001')
tibble_filter <- rename(tibble_filter, '2002' = 'X2002')
tibble_filter <- rename(tibble_filter, '2003' = 'X2003')
tibble_filter <- rename(tibble_filter, '2004' = 'X2004')
tibble_filter <- rename(tibble_filter, '2005' = 'X2005')
tibble_filter$RightHanded <- ifelse(tibble_filter$RightHanded == 'yes', TRUE, FALSE)
tibble_filter
#6
#I used the gather function to change the wide form to the long form.
#I created a 'testt' column to create a dummy column, and used 'mutate', 'str_match', and 'as.numeric' command to get indivdual numeric columns.
#I deleted the perfomance column then, by setting pefomance to 'Null' in the 'mutate' function.
#Then again used the 'relocate' function, after 'mutate' to add and relocate the 'TRows' column.
tibble_6 <- gather(tibble_filter, key = 'year', value = 'perfomance', '2000','2001', '2002', '2003', '2004', '2005')
tibble_6 <- tibble_6 %>%
  mutate(
    testt = str_match(perfomance, "(\\d+) innings, (\\d+) outs, (-?\\d+) runs, (\\d+) balls"),
    Innings = as.numeric(testt[, 2]),  
    Outs = as.numeric(testt[, 3]),     
    Runs = as.numeric(testt[, 4]),     
    Balls = as.numeric(testt[, 5])     
  ) %>%
  select(-testt)
tibble_6 <- tibble_6 %>% mutate(perfomance = NULL)
tibble_6 <- tibble_6 %>% mutate(TRows = row_number())
tibble_6 <- relocate(tibble_6, 'TRows', .before = Player)
tibble_6
#9
#I used the filter command to exclude the rows where Balls faced is zero.
#I observed an impossible value, which I removed by using a condition inside a filter command, because it is not possible to have more outs than the innings played.
tibble_6 <- tibble_6 %>% filter(Balls != 0)
tibble_6 <- tibble_6 %>% filter(Outs <= Innings)
head(tibble_6,10)
tibble_9 <- tibble_6
#10
#I set a random data seed, for 70 rows. And sorted out tibble according to 'TRows'.
set.seed(1917716)
tibble_10 <- sample_n(tibble_9,70)
tibble_10 <- arrange(tibble_10, TRows)
head(tibble_10,10)
#11
#I inserted new columns 'pct_out', and 'run_rate' according to the given conditions.
#I used 'filter' with a condition and 'min', 'max' functions to get the desired results.
tibble_10 <- tibble_10 %>% mutate(pct_out = round((Outs / Innings) * 100, 2))
tibble_10 <- tibble_10 %>% mutate(run_rate = round((Runs / Balls), 3))
tibble_10 <- tibble_10 %>% filter(Innings > 9)

lowest_out <- tibble_10 %>% filter(pct_out == min(pct_out)) %>% select(Player, pct_out, year)                            
lowest_out

highest_rate <- tibble_10 %>% filter(run_rate == max(run_rate)) %>% select(Player, run_rate, year)
highest_rate

#12
#I installed 'ggplot2' package, loaded it and then used 'ggplot' function to create a graph.
tibble_10 <- arrange(tibble_10, year)
ggplot(data = tibble_10, aes(y = run_rate, x = as.factor(year))) + geom_boxplot(aes(fill=RightHanded), colour = 'pink') + theme_bw()

#13
#I used 'ggplot' function again to create two boxplots.
ggplot(data = tibble_10, aes(y = run_rate, x = RightHanded)) + geom_boxplot(aes(fill=RightHanded), colour = 'red') + theme_bw()
ggplot(data = tibble_10, aes(y = pct_out, x = RightHanded)) + geom_boxplot(aes(fill=RightHanded), colour = 'pink') + theme_bw()
