
rm(list = ls())
gc()
library(data.table)
library(dplyr)
library(ggplot2)
setwd("../data/")
data <- fread("World Bank income group.csv")
head(data)
unique(data$Location)
setnames(data, "Period", "Year")
# [1] "Low-income"          "High-income"         "Lower-middle-income"
# [4] "Upper-middle-income"  


phy.cols <- c("#F2A1A7","#349839","#EABB77","#C9A1CA","#9BD7F3","#FA8072")
p <- ggplot(data=data, aes(x=Year, y=Value, group=Location, colour=Location)) +
  geom_point(size=3) +
  geom_line() +
  labs(x="Year", y="Number of reported cases") +
  scale_x_continuous(breaks=seq(2006, 2024, by=1)) +
  geom_text(aes(label=sprintf("%.0f", Value)), vjust=-0.5, hjust=0.5, size=3) +
  scale_colour_manual(values=phy.cols) +
  theme_minimal()  
p 

