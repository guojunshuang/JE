rm(list = ls())
gc()
library(data.table)
library(dplyr)
library(ggplot2)
library(readxl)
setwd("../data/")
data_all <- read_excel("JE_vaccination_coverage.xlsx", sheet = 1)
head(data_all)
setnames(data_all, "YEAR", "Year")
setnames(data_all, "NAME", "location")
setnames(data_all, "COVERAGE", "Value")
head(data_all)
unique(data_all$location)
# [1] "Japan"                            "Sri Lanka"                       
# [3] "Cambodia"                         "Nepal"                           
# [5] "China"                            "Malaysia"                        
# [7] "Republic of Korea"                "Thailand"                        
# [9] "Viet Nam"                         "India"                           
# [11] "Myanmar"                          "Indonesia"                       
# [13] "Lao People's Democratic Republic"
data  <- subset(data_all,
                (location %in% c("Lao People's Democratic Republic")))
p1 <- ggplot(data = data, aes(x=Year, y=Value)) +
  geom_point(size=3,color = "lightpink") +
  geom_line() +
  labs(x="Year", y="Administrative coverage (%)",title = "Lao People's Democratic Republic") +
  scale_x_continuous(breaks=seq(2006, 2024, by=1)) +
  geom_text(aes(label=sprintf("%.1f", Value)), vjust=-0.5, hjust=0.5, size=3) +
  geom_line(color = "lightpink") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 0.5)) 
p1 
