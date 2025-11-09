
library(dplyr)
library(ggplot2)
library(openxlsx)
library(data.table)
setwd("../data/")
dataall <- fread("2004-2020Nationwide_month.txt",
                 sep = "\t",header = T)
 
data <- dataall %>%
  filter(CNAME == "全国")
colnames(data)

ggplot(data, aes(x = seq_along(year), y = incidence)) +
  geom_line(color = "blue") +
  scale_x_continuous(
    breaks = which(!duplicated(data$year)), 
    labels = data$year[!duplicated(data$year)]  
  ) +
  labs(title = "", x = "year", y = "incidence") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5, size = 10)) 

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


# death
dataall_summarized <- fread("2004-2020Nationwide_month_Radar1.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
ggradar(dataall_summarized,
        values.radar = c("0","1000","2000"),
        grid.min = 0,      
        grid.mid = 1000, 
        grid.max=2000)
b <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","1000","2000"),  
  grid.min = 0, grid.mid = 1000, grid.max = 2000, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#f2615f"),
  background.circle.colour = "white", 
  gridline.mid.colour = "grey",  
  legend.position = "bottom" 
)


# death_rate
dataall_summarized <- fread("2004-2020Nationwide_month_Radar4.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
b <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","1.25","2.5"),  
  grid.min = 0, grid.mid = 1.25, grid.max = 2.5, 
  group.line.width = 1, 
  group.point.size = 3, 
  group.colours = c("#ca7499"), 
  background.circle.colour = "white", 
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)


#  incidence
dataall_summarized <- fread("2004-2020Nationwide_month_Radar2.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
c <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","20000","40000"),  
  grid.min = 0, grid.mid = 20000, grid.max = 40000, 
  group.line.width = 1,  
  group.point.size = 3, 
  group.colours = c("#02ae75"), 
  background.circle.colour = "white", 
  gridline.mid.colour = "grey", 
  legend.position = "bottom" 
)


#  incidence_rate
dataall_summarized <- fread("2004-2020Nationwide_month_Radar3.txt",
                            sep = "\t",header = T)
head(dataall_summarized)
c <- ggradar(  
  dataall_summarized,  
  values.radar = c("0","25","50"),  
  grid.min = 0, grid.mid = 25, grid.max = 50, 
  group.line.width = 1,  
  group.point.size = 3, 
  group.colours = c("#ed7d31"), 
  background.circle.colour = "white", 
  gridline.mid.colour = "grey", 
  legend.position = "bottom"
)

