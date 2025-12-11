#Load in Library and excel sheet

library(readxl)
library(ggpubr)
library(tidyverse)
library(ggplot2)
library(forcats)
data <- read_excel("C:\\Users\\Pearl\\OneDrive - Wayne State University\\Documents\\Coding\\FL_Annual_UE_Rate.xlsx")

#Data Cleaning and Pre-processing
na.omit(data)

#Descriptive Statistics
summary(data)

Mode <- function(data) {
  ux <- unique(data)
  tab <- tabulate(match(data, ux))
  ux[tab == max(tab)]
}


Mode(data$Unemployment_Rate)

sd(data$Unemployment_Rate)

#Data Visualization
  #Histogram
ggplot(data) +
  aes(x = Unemployment_Rate) +
  geom_histogram(aes(y = ..density..), bins = 20) +
  geom_density()

  #Bar Chart
ggplot(data = data, aes(observation_date, Unemployment_Rate)) +
  stat_summary(fun = "mean", geom = "bar",
               fill = "navy") +
  labs(title = "Mean Unemployment Rate by Year",
       x = "Year",
       y = "Unemployment Rate (Percent)")
 
   #Box Plot
ggplot(data, aes(x = observation_date, y = Unemployment_Rate)) +
  geom_boxplot() +
  labs(title = "Unemployment Rates (Percent) by Years",
       x = "Group",
       y = "Value") +
  theme_minimal()
  
#Correlation
data$observation_date <- as.numeric(data$observation_date)
data$Unemployment_Rate <- as.numeric(data$Unemployment_Rate)
  cor.test(data$observation_date, data$Unemployment_Rate, method = "pearson")

#Model
model <- lm(data = data, Unemployment_Rate ~ observation_date)
preds <- data.frame(observation_date = 3.1)
predict(model, newdata = preds)
summary(model)
  
plot(model, pch = 16, col = "blue")
abline(model)