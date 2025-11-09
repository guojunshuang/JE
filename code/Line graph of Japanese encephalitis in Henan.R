rm(list = ls())
gc()
library(data.table)
library(dplyr)
library(ggplot2)
setwd("../data/")
dataall <- fread("2004-2020Nationwide.txt",
                 sep = "\t",header = T)
unique(dataall$CNAME)
data <- dataall %>%
  filter(CNAME == "河南省")
colnames(data)
p1 <- ggplot(data = data, aes(x=year, y=incidence)) +
  geom_point(size=3,color = "#02ae75") +
  geom_line() +
  labs(x="Year", y="Number of patients") +
  scale_x_continuous(breaks=seq(2004, 2020, by=1)) +
  geom_text(aes(label=sprintf("%.0f", incidence)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "#02ae75") +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p1 

p2 <- ggplot(data = data, aes(x=year, y=death)) +
  geom_point(size=3,color = "#f2615f") +
  geom_line() +
  labs(x="Year", y="Number of death patients") +
  scale_x_continuous(breaks=seq(2004, 2020, by=1)) +
  geom_text(aes(label=sprintf("%.0f", death)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "#f2615f")+
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p2 


p3 <- ggplot(data = data, aes(x=year, y=incidence_rate)) +
  geom_point(size=3,color = "#ed7d31") +
  geom_line() +
  labs(x="Year", y="Incidence (/100000)") +
  scale_x_continuous(breaks=seq(2004, 2020, by=1)) +
  geom_text(aes(label=sprintf("%.4f", incidence_rate)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "#ed7d31") +
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p3 


p4 <- ggplot(data = data, aes(x=year, y=death_rate)) +
  geom_point(size=3,color = "#ca7499") +
  geom_line() +
  labs(x="Year", y="Mortality (/100000)") +
  scale_x_continuous(breaks=seq(2004, 2020, by=1)) +
  geom_text(aes(label=sprintf("%.4f", death_rate)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "#ca7499")+
  theme_minimal() + 
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p4 
