                              #Students Performance Analysis in R

#Motive : investigate the factors affecting academic performance of students 
#using descriptive statistics, visualizations, hypothesis testing, and ANOVA.

#############################################################################
                           LIBRARIES
############################################################################
library(tidyverse) #this package loads everything including ggplot for graphs,
#group_by,summarise,as well as pipe function hence we can simply call this 
#package instead
library(magrittr) # for pipes function
library(dplyr) #for group_by and summarise functions

##############################################################################
                            DATASET
##############################################################################
StudentsPerformance <- read.csv("C:/Users/786/Desktop/R sem 3/Projects R/StudentsPerformance.csv")
View(StudentsPerformance)

# breakdown of the dataset
head(StudentsPerformance) #gives first few values of dataset
str(StudentsPerformance) #tells about the structure of data including no. of observations 
summary(StudentsPerformance) #summary of all variables
names(StudentsPerformance) #gives names of all the variables involved 

# check for any NA or missing values
colSums(is.na(StudentsPerformance))

##############################################################################
                          DESCRIPTIVE STATISTICS
##############################################################################

#1 maths score
mean(StudentsPerformance$math.score) #mean value for maths score
median(StudentsPerformance$math.score) #median value for maths score
sd(StudentsPerformance$math.score) # standard dev for maths score

#2 reading score
mean(StudentsPerformance$reading.score) #mean value for reading score
median(StudentsPerformance$reading.score) #median value for reading score
sd(StudentsPerformance$reading.score) # standard dev for reading score

#3 writing score
mean(StudentsPerformance$writing.score) #mean value for writing score
median(StudentsPerformance$writing.score) #median value for writing score
sd(StudentsPerformance$writing.score) # standard dev for writing score

# Reading has the highest average score among
# the three subjects.

###############################################################################
                              VISUALISATION 
##############################################################################

#maths score
#histogram
ggplot(StudentsPerformance,
       aes(x=math.score))+
  geom_histogram(binwidth=5)

# The distribution is not perfectly normal and
# shows noticeable variability in math scores.

#boxplot for math score
ggplot(StudentsPerformance,
       aes(x=gender,
           y=math.score,colour=gender)) +
  geom_boxplot()
# based on the boxplot the gender doesnt affect maths score significantly infact
#there is a small negligible difference between the genders

#boxplot for lunch
ggplot(StudentsPerformance,
       aes(x=lunch,
           y=math.score))+
  geom_boxplot()

# The boxplot suggests that there is no obvious
# visual difference in math scores between lunch
# groups.

#scatterplot between the reading and writing score
ggplot(StudentsPerformance,
       aes(x=reading.score,
           y=writing.score))+
  geom_point()
#there is a strong relationship between reading and writing score so those
#who read well also tend to write well hence there is a strong positive 
#relationship

#correlation to test the relationship
correlation_1 <- cor(StudentsPerformance$reading.score,
    StudentsPerformance$writing.score)

correlation_1

# 0.9546 is the correlation hence it is a strong and positive correlation as the 
#reading score increases the writing score also increases so there is a linear
#relationship between the two

###############################################################################
                               T TEST
###############################################################################
#performing the t test to check if male and female perform differently

# H0: There is no significant difference in the average
# math scores of male and female students.

# H1: There is a significant difference in the average
# math scores of male and female students.

t.test(math.score~gender,
       data=StudentsPerformance)

#p value is  8.421e-08 the p value is less than 0.05 hence we reject the h0 and 
#the hypothesis so there is a significant difference between math scores of male
# and female.

#an impotant point to be noted here is that the boxplot for the gender and math score showed 
#very small close to negligible difference between the two however due to individual
#observations included in the t test,it shows that there is a signficant difference
#between the math score of both male and female as it yielded the p value of
# less than 0.05 hence the hypothesis is rejected and the results vary between the
#two methods.

#now we will perform anova table to test if the parental education's level 
#affect the math score of students since we are using levels of parental 
#education,it is divided into several groups and t test cannot be performed as
#it requires max 2 groups to test the hypothesis i.e male and female in case of
#gender.

###############################################################################
                                ANOVA TEST
###############################################################################

# H0:
# All parental education groups have the same
# average math score.

# H1:
# At least one parental education group has a
# different average math score.

anova_model <- aov(math.score~parental.level.of.education,data=StudentsPerformance)
summary(anova_model)

#the p value obtained from anova is less tham 0.05 hence we reject the 
#hypothesis and the evidence suggests that there is a significant relationship 
#between  the parental level of education and the maths score of students and
# H0 is rejected so parental level of education does affect the maths score
#of student and all means are not equal to eachother

###############################################################################
                        AVERAGE MATHS SCORE BY GENDER
###############################################################################

#now we shall calculate the average of maths score categorised by gender,to
#make the code easier to read we will use pipe functions.


StudentsPerformance %>%
  group_by(gender)  %>%
  summarise(mean_maths = mean(math.score))

#   gender mean_maths
#<chr>       <dbl>
#  1 female       63.6
#2 male         68.7

# the output tells us that male have a greater math score than female 
# and this table provides the actual values unlike t test that only states 
#that there is a significant difference between the two.

###############################################################################
                    Average Math Score by Race/Ethnicity
###############################################################################

#we shall use the pipe function again to improve the readibility of the code

StudentsPerformance %>%
group_by(race.ethnicity) %>%
summarise(avg_score = mean(math.score))

#race.ethnicity avg_score
#<chr>              <dbl>
 # 1 group A             61.6
#2 group B             63.5
#3 group C             64.5
#4 group D             67.4
#5 group E             73.8

# this table provides us with the estimated average values of maths scores of
#different ethnicities and# Group E has the highest average math score.
