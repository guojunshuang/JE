rm(list = ls())
gc()
library(openxlsx)

setwd("../data/")
data2004 <- read.xlsx("2004年统计表.xlsx", sheet = 1)
data2005 <- read.xlsx("2005年统计表.xlsx", sheet = 1)
data2006 <- read.xlsx("2006年统计表.xlsx", sheet = 1)
data2007 <- read.xlsx("2007年统计表.xlsx", sheet = 1)
data2008 <- read.xlsx("2008年统计表.xlsx", sheet = 1)
data2009 <- read.xlsx("2009年统计表.xlsx", sheet = 1)
data2010 <- read.xlsx("2010年统计表.xlsx", sheet = 1)
data2011 <- read.xlsx("2011年统计表.xlsx", sheet = 1)
data2012 <- read.xlsx("2012年统计表.xlsx", sheet = 1)
data2013 <- read.xlsx("2013年统计表.xlsx", sheet = 1)
data2014 <- read.xlsx("2014年统计表.xlsx", sheet = 1)
data2015 <- read.xlsx("2015年统计表.xlsx", sheet = 1)
data2016 <- read.xlsx("2016年统计表.xlsx", sheet = 1)
data2017 <- read.xlsx("2017年统计表.xlsx", sheet = 1)
data2018 <- read.xlsx("2018年统计表.xlsx", sheet = 1)
data2019 <- read.xlsx("2019年统计表.xlsx", sheet = 1)
data2020 <- read.xlsx("2020年统计表.xlsx", sheet = 1)
dataall <- rbind(data2004, data2005, data2006, data2007, data2008, data2009, data2010,
                 data2011, data2012, data2013, data2014, data2015, data2016, data2017,
                 data2018, data2019, data2020)

colnames(dataall)
colnames(dataall)[colnames(dataall) == "年"] <- "year"
colnames(dataall)[colnames(dataall) == "地区"] <- "CNAME"
colnames(dataall)[colnames(dataall) == "发病数"] <- "incidence"
colnames(dataall)[colnames(dataall) == "死亡数"] <- "death"
colnames(dataall)[colnames(dataall) == "发病率(1/10万)"] <- "incidence_rate"
colnames(dataall)[colnames(dataall) == "死亡率(1/10万)"] <- "death_rate"
library(dplyr)
library(data.table)

dataall <- dataall %>%
  mutate(
    incidence = as.numeric(incidence),
    death = as.numeric(death),
    incidence_rate = as.numeric(incidence_rate),
    death_rate = as.numeric(death_rate)
  )

fwrite(dataall,"2004-2020Nationwide.txt",row.names = F,sep = "\t",quote = F)
dataall_summarized <- dataall %>%
  group_by(CNAME) %>%
  summarise(
    incidence = sum(incidence, na.rm = TRUE),
    death = sum(death, na.rm = TRUE),
    incidence_rate = sum(incidence_rate, na.rm = TRUE),
    death_rate = sum(death_rate, na.rm = TRUE)
  )
fwrite(dataall_summarized,"2004-2020Nationwide_Regional_consolidation.txt",row.names = F,sep = "\t",quote = F)

data <- dataall_summarized %>%
  filter(CNAME != "全国")

china <- "China.geojson"
nine <- "nine_line.geojson"
china_sf <- sf::read_sf(china)
nine_sf <- sf::read_sf(nine)

china <- dplyr::left_join(china_sf,data,by= "CNAME")

map <- ggplot() + 
  geom_sf(data = china,aes(fill = incidence),size=.5,color="black") + 
  geom_sf(data = nine_sf) + 
  coord_sf(ylim = c(1869414.769862395,7187874.74616931),crs = 3857)+
  scale_fill_gradient(name = "Incidence",
                      low = "white",
                      high = "red",
                      n.breaks = 20,
                      guide = guide_legend(keywidth=1.5,keyheight=1.5))+
  labs(title = "The cases of JE from 2004 to 2020") 
map


nine_map <- ggplot() +
  geom_sf(data = china,aes(fill = incidence))+ 
  geom_sf(data = nine_sf)+
  scale_fill_gradient(low = "white",
                      high = "red",
                      n.breaks = 20)+ 
  coord_sf(ylim = c(278392.10080518876,2991845.069153875),
           xlim = c(11631734.185889415,13868701.579770062),crs = 3857)+
  theme(legend.position = "none", plot.margin = unit(c(0, 0, 0, 0), "mm"),
        panel.border = element_rect(fill = NA,color = "grey10",linetype = 1,linewidth = 0.5))


figure<-
  ggdraw(map) +
  draw_plot(nine_map, 
            x = 0.71,y = 0.05, 
            width = 0.15,height = 0.25)
figure

