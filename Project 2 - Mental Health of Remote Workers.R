# Question 1 Load the CSV file into RStudio and view the first six rows


# Clear all the data sets and variables from my RStudio
rm(list=ls())


# Load packages
library(ggplot2)
library(dplyr)
library(readr)
library(tidyverse)


# Import data set
mental_health = read.csv(
  "C:/Users/emmab/OneDrive/Desktop/mental_health_remote_workers.csv",
  header = TRUE,
  stringsAsFactors = FALSE
)


# View the first six rows of the data set
head(mental_health)


# Question 2 Identify the number of rows and columns, variable names, and data types


# Display the number of rows and columns
dim(mental_health)


# Display the variable names
names(mental_health)


# Display the data types of each variable
str(mental_health)


# Question 3 Check for missing values, duplicate records, inconsistent entries, and unusual values


# Check for missing values in each column
colSums(is.na(mental_health))


# Check for duplicate records
sum(duplicated(mental_health))


# Check for inconsistent entries
unique(mental_health$Employee_ID)
unique(mental_health$Name)
summary(mental_health$Age)
unique(mental_health$Gender)
unique(mental_health$Country)
unique(mental_health$Job_Role)
summary(mental_health$Experience_Years)
unique(mental_health$Work_Mode)
summary(mental_health$Hours_Worked_Per_Week)
summary(mental_health$Productivity_Score)
unique(mental_health$Mental_Health_Status)
summary(mental_health$Burnout_Score)
summary(mental_health$Sleep_Hours_Per_Day)
unique(mental_health$Exercise_Frequency)
summary(mental_health$Work_Life_Balance_Rating)
unique(mental_health$Has_Access_To_Therapist)
unique(mental_health$Willing_To_Return_Onsite)
summary(mental_health$Remote_Setup_Satisfaction)
unique(mental_health$Internet_Issues_Frequency)
summary(mental_health$Team_Communication_Effectiveness)


# Check for unusual values in numerical variables
summary(mental_health)


# Check for potential outliers in numerical variables
boxplot(mental_health$Age, col = "pink")
boxplot(mental_health$Experience_Years, col = "pink")
boxplot(mental_health$Hours_Worked_Per_Week, col = "pink")
boxplot(mental_health$Productivity_Score, col = "pink")
boxplot(mental_health$Burnout_Score, col = "pink")
boxplot(mental_health$Sleep_Hours_Per_Day, col = "pink")
boxplot(mental_health$Work_Life_Balance_Rating, col = "pink")
boxplot(mental_health$Remote_Setup_Satisfaction, col = "pink")
boxplot(mental_health$Team_Communication_Effectiveness, col = "pink")


# Question 4 Handle missing values, remove duplicate records, delete unnecessary rows, correct inconsistent entries, and identify potential data entry errors


# Remove missing values to avoid problems when analysing the data
mental_health = na.omit(mental_health)


# Remove duplicate records to prevent repeated data from affecting the results
mental_health = mental_health[!duplicated(mental_health), ]


# Check categorical variables for inconsistent entries and possible data entry errors
unique(mental_health$Gender)
unique(mental_health$Country)
unique(mental_health$Job_Role)
unique(mental_health$Work_Mode)
unique(mental_health$Mental_Health_Status)
unique(mental_health$Exercise_Frequency)
unique(mental_health$Internet_Issues_Frequency)
unique(mental_health$Has_Access_To_Therapist)
unique(mental_health$Willing_To_Return_Onsite)


# No inconsistent entries found requiring correction


# Check numerical variables for unusual values and possible data entry errors
summary(mental_health$Age)
summary(mental_health$Experience_Years)
summary(mental_health$Hours_Worked_Per_Week)
summary(mental_health$Productivity_Score)
summary(mental_health$Burnout_Score)
summary(mental_health$Sleep_Hours_Per_Day)
summary(mental_health$Work_Life_Balance_Rating)
summary(mental_health$Remote_Setup_Satisfaction)
summary(mental_health$Team_Communication_Effectiveness)


# Question 5 Convert variables into appropriate formats, such as numeric, character, date, or factor, as needed


# Check the data types to see if any variables need converting
str(mental_health)


# Convert categorical variables into factors so R can treat them as groups
mental_health$Gender = as.factor(mental_health$Gender)
mental_health$Country = as.factor(mental_health$Country)
mental_health$Job_Role = as.factor(mental_health$Job_Role)
mental_health$Work_Mode = as.factor(mental_health$Work_Mode)
mental_health$Mental_Health_Status = as.factor(mental_health$Mental_Health_Status)
mental_health$Exercise_Frequency = as.factor(mental_health$Exercise_Frequency)
mental_health$Internet_Issues_Frequency = as.factor(mental_health$Internet_Issues_Frequency)
mental_health$Has_Access_To_Therapist = as.factor(mental_health$Has_Access_To_Therapist)
mental_health$Willing_To_Return_Onsite = as.factor(mental_health$Willing_To_Return_Onsite)


# Check that the categorical variables have been converted correctly
str(mental_health)


# Question 6 Perform data wrangling with rename columns, select relevant variables, filter observations, arrange records, and create new variables


# Rename columns to make them easier to understand and use
mental_health = mental_health %>%
  rename(Weekly_Work_Hours = Hours_Worked_Per_Week,
         Daily_Sleep_Hours = Sleep_Hours_Per_Day)


# Select variables relevant to analysing employee mental health and work patterns
mental_health_selected = mental_health %>%
  select(Employee_ID, Age, Gender, Work_Mode,
         Weekly_Work_Hours, Burnout_Score,
         Daily_Sleep_Hours, Mental_Health_Status)


# Filter remote employees so their data can be analysed separately
remote_workers = mental_health %>%
  filter(Work_Mode == "Remote")


# Filter employees with burnout scores above 70 to examine higher scores separately
high_burnout = mental_health %>%
  filter(Burnout_Score > 70)


# Arrange burnout scores from highest to lowest to identify employees with the highest scores
mental_health_sorted = mental_health %>%
  arrange(desc(Burnout_Score))


# Create a new category to compare employees with burnout scores above and at or below 70
mental_health = mental_health %>%
  mutate(High_Burnout = ifelse(Burnout_Score > 70, "Yes", "No"))


# Check how many employees fall into each burnout score category
table(mental_health$High_Burnout)


# Question 7 Calculate the mean, median, minimum, maximum, and other descriptive statistics for numerical variables


# Calculate the mean for numerical variables
mean(mental_health$Age)
mean(mental_health$Experience_Years)
mean(mental_health$Weekly_Work_Hours)
mean(mental_health$Productivity_Score)
mean(mental_health$Burnout_Score)
mean(mental_health$Daily_Sleep_Hours)
mean(mental_health$Work_Life_Balance_Rating)
mean(mental_health$Remote_Setup_Satisfaction)
mean(mental_health$Team_Communication_Effectiveness)


# Calculate the median for numerical variables
median(mental_health$Age)
median(mental_health$Experience_Years)
median(mental_health$Weekly_Work_Hours)
median(mental_health$Productivity_Score)
median(mental_health$Burnout_Score)
median(mental_health$Daily_Sleep_Hours)
median(mental_health$Work_Life_Balance_Rating)
median(mental_health$Remote_Setup_Satisfaction)
median(mental_health$Team_Communication_Effectiveness)


# Calculate the minimum values
min(mental_health$Age)
min(mental_health$Experience_Years)
min(mental_health$Weekly_Work_Hours)
min(mental_health$Productivity_Score)
min(mental_health$Burnout_Score)
min(mental_health$Daily_Sleep_Hours)
min(mental_health$Work_Life_Balance_Rating)
min(mental_health$Remote_Setup_Satisfaction)
min(mental_health$Team_Communication_Effectiveness)


# Calculate the maximum values
max(mental_health$Age)
max(mental_health$Experience_Years)
max(mental_health$Weekly_Work_Hours)
max(mental_health$Productivity_Score)
max(mental_health$Burnout_Score)
max(mental_health$Daily_Sleep_Hours)
max(mental_health$Work_Life_Balance_Rating)
max(mental_health$Remote_Setup_Satisfaction)
max(mental_health$Team_Communication_Effectiveness)


# Calculate the standard deviation for numerical variables
sd(mental_health$Age)
sd(mental_health$Experience_Years)
sd(mental_health$Weekly_Work_Hours)
sd(mental_health$Productivity_Score)
sd(mental_health$Burnout_Score)
sd(mental_health$Daily_Sleep_Hours)
sd(mental_health$Work_Life_Balance_Rating)
sd(mental_health$Remote_Setup_Satisfaction)
sd(mental_health$Team_Communication_Effectiveness)


# Display summary statistics for numerical variables
summary(mental_health$Age)
summary(mental_health$Experience_Years)
summary(mental_health$Weekly_Work_Hours)
summary(mental_health$Productivity_Score)
summary(mental_health$Burnout_Score)
summary(mental_health$Daily_Sleep_Hours)
summary(mental_health$Work_Life_Balance_Rating)
summary(mental_health$Remote_Setup_Satisfaction)
summary(mental_health$Team_Communication_Effectiveness)


# Question 8 Analyse numerical variables by creating histograms to examine distributions and box plots to identify potential outliers


# Create a histogram showing the distribution of employee ages
ggplot(mental_health, aes(x = Age)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Employee Ages",
       x = "Age",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of years of experience
ggplot(mental_health, aes(x = Experience_Years)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Years of Experience",
       x = "Years of Experience",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of weekly work hours
ggplot(mental_health, aes(x = Weekly_Work_Hours)) +
  geom_histogram(binwidth = 5, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Weekly Work Hours",
       x = "Weekly Work Hours",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of productivity scores
ggplot(mental_health, aes(x = Productivity_Score)) +
  geom_histogram(binwidth = 10, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Productivity Scores",
       x = "Productivity Score",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of burnout scores
ggplot(mental_health, aes(x = Burnout_Score)) +
  geom_histogram(binwidth = 10, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Burnout Scores",
       x = "Burnout Score",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of daily sleep hours
ggplot(mental_health, aes(x = Daily_Sleep_Hours)) +
  geom_histogram(binwidth = 1, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Daily Sleep Hours",
       x = "Daily Sleep Hours",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of work-life balance ratings
ggplot(mental_health, aes(x = Work_Life_Balance_Rating)) +
  geom_histogram(binwidth = 1, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Work-Life Balance Ratings",
       x = "Work-Life Balance Rating",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of remote setup satisfaction
ggplot(mental_health, aes(x = Remote_Setup_Satisfaction)) +
  geom_histogram(binwidth = 1, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Remote Setup Satisfaction",
       x = "Remote Setup Satisfaction",
       y = "Frequency") +
  theme_minimal()


# Create a histogram showing the distribution of team communication effectiveness
ggplot(mental_health, aes(x = Team_Communication_Effectiveness)) +
  geom_histogram(binwidth = 1, fill = "pink", color = "deeppink") +
  labs(title = "Distribution of Team Communication Effectiveness",
       x = "Team Communication Effectiveness",
       y = "Frequency") +
  theme_minimal()


# Create a box plot to identify potential outliers in employee ages
ggplot(mental_health, aes(y = Age)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Employee Ages",
       y = "Age") +
  theme_minimal()


# Create a box plot to identify potential outliers in years of experience
ggplot(mental_health, aes(y = Experience_Years)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Years of Experience",
       y = "Years of Experience") +
  theme_minimal()


# Create a box plot to identify potential outliers in weekly work hours
ggplot(mental_health, aes(y = Weekly_Work_Hours)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Weekly Work Hours",
       y = "Weekly Work Hours") +
  theme_minimal()


# Create a box plot to identify potential outliers in productivity scores
ggplot(mental_health, aes(y = Productivity_Score)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Productivity Scores",
       y = "Productivity Score") +
  theme_minimal()


# Create a box plot to identify potential outliers in burnout scores
ggplot(mental_health, aes(y = Burnout_Score)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Burnout Scores",
       y = "Burnout Score") +
  theme_minimal()


# Create a box plot to identify potential outliers in daily sleep hours
ggplot(mental_health, aes(y = Daily_Sleep_Hours)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Daily Sleep Hours",
       y = "Daily Sleep Hours") +
  theme_minimal()


# Create a box plot to identify potential outliers in work-life balance ratings
ggplot(mental_health, aes(y = Work_Life_Balance_Rating)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Work-Life Balance Ratings",
       y = "Work-Life Balance Rating") +
  theme_minimal()


# Create a box plot to identify potential outliers in remote setup satisfaction
ggplot(mental_health, aes(y = Remote_Setup_Satisfaction)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Remote Setup Satisfaction",
       y = "Remote Setup Satisfaction") +
  theme_minimal()


# Create a box plot to identify potential outliers in team communication effectiveness
ggplot(mental_health, aes(y = Team_Communication_Effectiveness)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Boxplot of Team Communication Effectiveness",
       y = "Team Communication Effectiveness") +
  theme_minimal()


# Question 9 Analyse categorical variables by creating frequency tables and bar charts to identify the most common categories


# Create frequency tables for categorical variables
table(mental_health$Gender)
table(mental_health$Country)
table(mental_health$Job_Role)
table(mental_health$Work_Mode)
table(mental_health$Mental_Health_Status)
table(mental_health$Exercise_Frequency)
table(mental_health$Internet_Issues_Frequency)
table(mental_health$Has_Access_To_Therapist)
table(mental_health$Willing_To_Return_Onsite)


# Create a bar chart showing the distribution of gender
ggplot(mental_health, aes(x = Gender)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Gender",
       x = "Gender",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of countries
ggplot(mental_health, aes(x = Country)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Countries",
       x = "Country",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of job roles
ggplot(mental_health, aes(x = Job_Role)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Job Roles",
       x = "Job Role",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of work modes
ggplot(mental_health, aes(x = Work_Mode)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Work Modes",
       x = "Work Mode",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of mental health status
ggplot(mental_health, aes(x = Mental_Health_Status)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Mental Health Status",
       x = "Mental Health Status",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of exercise frequency
ggplot(mental_health, aes(x = Exercise_Frequency)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Exercise Frequency",
       x = "Exercise Frequency",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of internet issues frequency
ggplot(mental_health, aes(x = Internet_Issues_Frequency)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Internet Issues Frequency",
       x = "Internet Issues Frequency",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing access to a therapist
ggplot(mental_health, aes(x = Has_Access_To_Therapist)) +
  geom_bar(fill = "pink") +
  labs(title = "Access to a Therapist",
       x = "Has Access to Therapist",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing willingness to return onsite
ggplot(mental_health, aes(x = Willing_To_Return_Onsite)) +
  geom_bar(fill = "pink") +
  labs(title = "Willingness to Return Onsite",
       x = "Willing to Return Onsite",
       y = "Frequency") +
  theme_minimal()


# Create a bar chart showing the distribution of burnout scores above 70
ggplot(mental_health, aes(x = High_Burnout)) +
  geom_bar(fill = "pink") +
  labs(title = "Distribution of Burnout Scores Above 70",
       x = "Burnout Above 70",
       y = "Frequency") +
  theme_minimal()


# Question 10 Analyse relationships by using scatter plots and correlation analysis to explore relationships between numerical variables


# Create a scatter plot showing the relationship between age and burnout score
ggplot(mental_health, aes(x = Age, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Age vs Burnout Score",
       x = "Age",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between years of experience and burnout score
ggplot(mental_health, aes(x = Experience_Years, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Experience Years vs Burnout Score",
       x = "Experience Years",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between weekly work hours and burnout score
ggplot(mental_health, aes(x = Weekly_Work_Hours, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Weekly Work Hours vs Burnout Score",
       x = "Weekly Work Hours",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between productivity score and burnout score
ggplot(mental_health, aes(x = Productivity_Score, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Productivity Score vs Burnout Score",
       x = "Productivity Score",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between daily sleep hours and burnout score
ggplot(mental_health, aes(x = Daily_Sleep_Hours, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Daily Sleep Hours vs Burnout Score",
       x = "Daily Sleep Hours",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between work-life balance rating and burnout score
ggplot(mental_health, aes(x = Work_Life_Balance_Rating, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Work-Life Balance Rating vs Burnout Score",
       x = "Work-Life Balance Rating",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between remote setup satisfaction and burnout score
ggplot(mental_health, aes(x = Remote_Setup_Satisfaction, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Remote Setup Satisfaction vs Burnout Score",
       x = "Remote Setup Satisfaction",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between team communication effectiveness and burnout score
ggplot(mental_health, aes(x = Team_Communication_Effectiveness, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Team Communication Effectiveness vs Burnout Score",
       x = "Team Communication Effectiveness",
       y = "Burnout Score") +
  theme_minimal()


# Create a scatter plot showing the relationship between weekly work hours and daily sleep hours
ggplot(mental_health, aes(x = Weekly_Work_Hours, y = Daily_Sleep_Hours)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "pink") +
  labs(title = "Weekly Work Hours vs Daily Sleep Hours",
       x = "Weekly Work Hours",
       y = "Daily Sleep Hours") +
  theme_minimal()


# Calculate the correlation between age and burnout score
cor(mental_health$Age, mental_health$Burnout_Score)


# Calculate the correlation between years of experience and burnout score
cor(mental_health$Experience_Years, mental_health$Burnout_Score)


# Calculate the correlation between weekly work hours and burnout score
cor(mental_health$Weekly_Work_Hours, mental_health$Burnout_Score)


# Calculate the correlation between productivity score and burnout score
cor(mental_health$Productivity_Score, mental_health$Burnout_Score)


# Calculate the correlation between daily sleep hours and burnout score
cor(mental_health$Daily_Sleep_Hours, mental_health$Burnout_Score)


# Calculate the correlation between work-life balance rating and burnout score
cor(mental_health$Work_Life_Balance_Rating, mental_health$Burnout_Score)


# Calculate the correlation between remote setup satisfaction and burnout score
cor(mental_health$Remote_Setup_Satisfaction, mental_health$Burnout_Score)


# Calculate the correlation between team communication effectiveness and burnout score
cor(mental_health$Team_Communication_Effectiveness, mental_health$Burnout_Score)


# Calculate the correlation between weekly work hours and daily sleep hours
cor(mental_health$Weekly_Work_Hours, mental_health$Daily_Sleep_Hours)


# Question 11 Compare groups with appropriate visualisations and aggregation to compare outcomes across different categories


# Compare employee ages across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Age)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Employee Ages by Work Mode",
       x = "Work Mode",
       y = "Age") +
  theme_minimal()


# Compare years of experience across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Experience_Years)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Years of Experience by Work Mode",
       x = "Work Mode",
       y = "Years of Experience") +
  theme_minimal()


# Compare weekly work hours across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Weekly_Work_Hours)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Weekly Work Hours by Work Mode",
       x = "Work Mode",
       y = "Weekly Work Hours") +
  theme_minimal()


# Compare productivity scores across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Productivity_Score)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Productivity Scores by Work Mode",
       x = "Work Mode",
       y = "Productivity Score") +
  theme_minimal()


# Calculate the average burnout score for each work mode using aggregation
mental_health %>%
  group_by(Work_Mode) %>%
  summarise(Mean_Burnout = mean(Burnout_Score))


# Compare burnout scores across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Burnout_Score)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Burnout Scores by Work Mode",
       x = "Work Mode",
       y = "Burnout Score") +
  theme_minimal()


# Compare daily sleep hours across mental health status
ggplot(mental_health, aes(x = Mental_Health_Status, y = Daily_Sleep_Hours)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Daily Sleep Hours by Mental Health Status",
       x = "Mental Health Status",
       y = "Daily Sleep Hours") +
  theme_minimal()


# Compare work-life balance ratings across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Work_Life_Balance_Rating)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Work-Life Balance Ratings by Work Mode",
       x = "Work Mode",
       y = "Work-Life Balance Rating") +
  theme_minimal()


# Compare remote setup satisfaction across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Remote_Setup_Satisfaction)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Remote Setup Satisfaction by Work Mode",
       x = "Work Mode",
       y = "Remote Setup Satisfaction") +
  theme_minimal()


# Compare team communication effectiveness across work modes
ggplot(mental_health, aes(x = Work_Mode, y = Team_Communication_Effectiveness)) +
  geom_boxplot(fill = "pink") +
  labs(title = "Team Communication Effectiveness by Work Mode",
       x = "Work Mode",
       y = "Team Communication Effectiveness") +
  theme_minimal()


# Additional Analysis - New R Skills


# 1 Quartiles divide the data into four equal parts and help us understand the distribution of values
quantile(mental_health$Burnout_Score)


# 2 Interquartile range measures the spread of the middle 50% of the data and is calculated by Q3-Q1
IQR(mental_health$Burnout_Score)


# 3 Variance measures how spread out the data is by calculating the squared deviations from the mean
var(mental_health$Productivity_Score)


# 4 Proportions show the fraction of observations in each category and can be converted into percentages by multiplying by 100
prop.table(table(mental_health$Work_Mode)) * 100


# 5 The sort() function with decreasing = TRUE orders frequencies from highest to lowest, making it easier to identify the most common categories
sort(table(mental_health$Job_Role), decreasing = TRUE)


# 6 The cut() function converts numerical data into categorical groups by dividing values into specified intervals
mental_health$Age_Group = cut(mental_health$Age,
                              breaks = c(0, 30, 40, 50, Inf),
                              labels = c("30 or younger", "31-40", "41-50", "Over 50"))
table(mental_health$Age_Group)


# 7 The n_distinct() function counts the number of unique values in a variable without counting repeated values
n_distinct(mental_health$Country)


# 8 The slice_max() function selects a specified number of observations with the highest values in a variable
top_burnout = mental_health %>%
  slice_max(Burnout_Score, n = 5, with_ties = FALSE) %>%
  select(Employee_ID, Burnout_Score)
print(top_burnout)


# 9 A density plot shows the distribution of numerical data using a smooth curve, making it easier to identify where values are concentrated
ggplot(mental_health, aes(x = Burnout_Score)) +
  geom_density(fill = "pink", color = "deeppink", alpha = 0.5) +
  labs(title = "Density Plot of Burnout Scores",
       x = "Burnout Score",
       y = "Density") +
  theme_minimal()


# 10 A violin plot compares the distribution of numerical data across different categories, with wider sections indicating where values are more concentrated
ggplot(mental_health, aes(x = Work_Mode, y = Burnout_Score)) +
  geom_violin(fill = "pink", color = "deeppink") +
  labs(title = "Violin Plot of Burnout Scores by Work Mode",
       x = "Work Mode",
       y = "Burnout Score") +
  theme_minimal()


# 11 The lm() function creates a linear regression model to examine how an independent variable predicts a dependent variable
burnout_model = lm(Burnout_Score ~ Weekly_Work_Hours, data = mental_health)


# The summary() function displays the regression coefficients, R-squared, and p-values to help interpret the model
summary(burnout_model)


# 12 A scatter plot with a linear regression line shows the relationship between two numerical variables, with the line indicating the overall trend
ggplot(mental_health, aes(x = Weekly_Work_Hours, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "deeppink") +
  labs(title = "Linear Regression of Work Hours and Burnout Score",
       x = "Weekly Work Hours",
       y = "Burnout Score") +
  theme_minimal()


# 13 Linear regression helps us understand how changes in an independent variable, such as daily sleep hours, are associated with changes in a dependent variable, such as burnout score
sleep_model = lm(Burnout_Score ~ Daily_Sleep_Hours, data = mental_health)


# The summary() function helps evaluate the strength, direction, and statistical significance of the relationship
summary(sleep_model)


# 14 The geom_smooth(method = "lm") function adds a linear regression line to visualise the direction and overall trend of the relationship between two numerical variables
ggplot(mental_health, aes(x = Daily_Sleep_Hours, y = Burnout_Score)) +
  geom_point(color = "pink") +
  geom_smooth(method = "lm", se = FALSE, color = "deeppink") +
  labs(title = "Linear Regression of Sleep Hours and Burnout Score",
       x = "Daily Sleep Hours",
       y = "Burnout Score") +
  theme_minimal()