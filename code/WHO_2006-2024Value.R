rm(list = ls())
gc()
library(data.table)
library(dplyr)
library(ggplot2)
setwd("../data/")
data <- fread("Global.csv")
head(data)
# colnames(dataall)[colnames(dataall) == "Period"] <- "Year" 
setnames(data, "Period", "Year")
p1 <- ggplot(data = data, aes(x=Year, y=Value)) +
  geom_point(size=3,color = "#02ae75") +
  geom_line() +
  labs(x="Year", y="Number of reported cases") +
  scale_x_continuous(breaks=seq(2006, 2024, by=1)) +
  geom_text(aes(label=sprintf("%.0f", Value)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "#02ae75") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p1 

