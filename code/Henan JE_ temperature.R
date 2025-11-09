rm(list=ls())
gc()
library(dlnm)
library(splines)
library(tsModel)
library(ggplot2)
library(viridis)
library(readxl)
setwd("../data/")
chic <- read_excel("HenanJE20004_2020.xlsx")
colnames(chic)
library(dplyr)
library(tidyr)
d1<-select(chic,c(yearmonth,Jecases,temp:runoff))
d2<- pivot_longer(d1,
                  cols = -"yearmonth",
                  names_to = "cate",
                  values_to = "value")

ggplot(d2, aes(as.Date(yearmonth), value, colour = cate)) +
  geom_line(linewidth = 1) +
  facet_grid(cate ~ ., scales = "free") +
  theme(legend.position = "none") + xlab("Date") + ylab("")

names(chic)
library(psych)
corr.test(select(chic,Jecases,temp:runoff),
          select(chic,Jecases,temp:runoff))

chic <- d1
head(chic)
argvar <- list(fun="ns",
               knots=quantile(chic$temp,c(10,75,90)/100,na.rm=TRUE))
arglag <- list(fun="ns",
               knots=c(1))

basis.tm <- crossbasis(chic$temp,
                       lag = 2,
                       argvar = argvar,
                       arglag = arglag)
basis.rhum<- crossbasis(chic$rhum,lag=1,
                      argvar = list(fun = "lin"),
                      arglag = list(fun = "strata"))

model <- glm(Jecases ~ basis.tm +ns(yearmonth, df = 4)+basis.rhum,      
             family = quasipoisson(),     
             data = chic,      
             na.action = na.exclude)
model
pred <- crosspred(basis.tm,         
                  model,         
                  at = seq(min(chic$temp, na.rm = TRUE), max(chic$temp, na.rm = TRUE), by = 0.5)) 
plot(pred,  xlab = "Temperature (°C)",  zlab = "Relative Risk",  ylab = "Lag (months)",  theta = 40,  
     phi = 25,   
     lphi = 30,    
     col = viridis(100))

pred$predvar[which.min(pred$allRRfit)]
thr <- -1.05
pred <- crosspred(basis.tm,         
                  model,         
                  at = seq(min(chic$temp, na.rm = TRUE), max(chic$temp, na.rm = TRUE), by = 0.5),         
                  cen = thr) 


plot(pred,  xlab = "Temperature (°C)",  zlab = "Relative Risk",  ylab = "Lag (months)",  theta = 40, 
     phi = 25,     
     lphi = 30,  
     col = viridis(100))


plot(pred, "contour", cex.axis=1.2,cex.main=1.5,cex.lab=1.5,
     xlab="Temperature(\u00B0C)", key.title=title("RR"),
     plot.title=title("",
                      xlab="Temperature(\u00B0C)",ylab="Lag(month)"))

