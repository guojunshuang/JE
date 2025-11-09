rm(list = ls())
gc()
library(dplyr)
library(ggplot2)
library(openxlsx)
library(data.table)
setwd("../data/")
dataall <- fread("2004-2020Nationwide_month.txt",
                 sep = "\t",header = T)

data <- dataall %>%
  filter(CNAME == "河南省")
colnames(data)

monthly_sum <- data %>%
  group_by(month) %>%
  summarise(
    total_incidence = sum(incidence, na.rm = TRUE),
    total_death = sum(death, na.rm = TRUE),
    total_incidence_rate = sum(incidence_rate, na.rm = TRUE),
    total_death_rate = sum(death_rate, na.rm = TRUE)
  )

View(monthly_sum)


colnames(data)
a <- ggplot(data, aes(x = seq_along(year), y = incidence)) +
  geom_line(color = "#02ae75", size = 1) +  
  geom_point(color = "goldenrod", size = 1) +    
  scale_x_continuous(
    breaks = which(!duplicated(data$year)),     
    labels = data$year[!duplicated(data$year)]  
  ) +
  labs(title = "", x = "Year", y = "Number of patients") +
  theme_classic(base_size = 12) +  
  theme(
    panel.grid.minor = element_blank(),   
    panel.grid.major = element_line(color = "gray80"),  
    axis.text.x = element_text(angle = 45, hjust = 0.8, size = 10), 
    axis.text.y = element_text(size = 10),  
    plot.title = element_text(hjust = 0.5, face = "bold"),  
    panel.background = element_rect(fill = "white"),  
    plot.background = element_rect(fill = "white"),   
    axis.line = element_line(color = "black")         
  )

a <- ggplot(data, aes(x = seq_along(year), y = death)) +
  geom_line(color = "#f2615f", size = 1) +  
  geom_point(color = "goldenrod", size = 1) +     
  scale_x_continuous(
    breaks = which(!duplicated(data$year)),     
    labels = data$year[!duplicated(data$year)]  
  ) +
  labs(title = "", x = "Year", y = "Number of death patients") +
  theme_classic(base_size = 12) +  
  theme(
    panel.grid.minor = element_blank(),   
    panel.grid.major = element_line(color = "gray80"),  
    axis.text.x = element_text(angle = 45, hjust = 0.8, size = 10),  
    axis.text.y = element_text(size = 10),   
    plot.title = element_text(hjust = 0.5, face = "bold"),  
    panel.background = element_rect(fill = "white"),  
    plot.background = element_rect(fill = "white"),   
    axis.line = element_line(color = "black")         
  )


library(devtools)
library(ggradar)
library(ggplot2)


dataall_summarized <- fread("2004-2020Henan_Month_Radar1.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
ggradar(dataall_summarized,
        values.radar = c("0","55","110"),
        grid.min = 0,      
        grid.mid =55, 
        grid.max=110)
b <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","55","110"),  
  grid.min = 0, grid.mid = 55, grid.max = 110, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#f2615f"), 
  background.circle.colour = "white",
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)

# death_rate
dataall_summarized <- fread("2004-2020Henan_Month_Radar4.txt",
                            sep = "\t",header = T)
head(dataall_summarized)

b <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","0.055","0.11"),  
  grid.min = 0, grid.mid = 0.055, grid.max = 0.11, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#ca7499"),  
  background.circle.colour = "white", 
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)


# incidence
dataall_summarized <- fread("2004-2020Henan_Month_Radar2.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
c <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","1050","2100"),  
  grid.min = 0, grid.mid = 1050, grid.max = 2100, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#02ae75"), 
  background.circle.colour = "white",
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)
ggsave("河南incidence雷达图.png", plot = c, width = 3, height = 3, dpi = 1200)

# incidence_rate
dataall_summarized <- fread("2004-2020Henan_Month_Radar3.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
c <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","1.25","2.5"),  
  grid.min = 0, grid.mid = 1.25, grid.max = 2.5, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#ed7d31"), 
  background.circle.colour = "white", 
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)

