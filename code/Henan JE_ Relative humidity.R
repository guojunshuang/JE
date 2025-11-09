
chic <- d1
head(chic)
argvar <- list(fun="ns",
               knots=quantile(chic$rhum,c(10,75,90)/100,na.rm=TRUE))
arglag <- list(fun="ns",
               knots=c(1))

basis.rhum <- crossbasis(chic$rhum,
                       lag = 2,
                       argvar = argvar,
                       arglag = arglag)
basis.tm<- crossbasis(chic$temp,lag=2,
                        argvar = list(fun = "lin"),
                        arglag = list(fun = "strata"))

model <- glm(Jecases ~ basis.rhum +ns(yearmonth, df = 4),      
             family = quasipoisson(),     
             data = chic,      
             na.action = na.exclude)
model
pred <- crosspred(basis.rhum,         
                  model,         
                  at = seq(min(chic$rhum, na.rm = TRUE), max(chic$rhum, na.rm = TRUE), by = 0.5)) 

plot(pred,  xlab = "Relative humidity (%)",  zlab = "Relative Risk",  ylab = "Lag (months)",  theta = 40,  
     phi = 25, 
     lphi = 30,  
     col = viridis(100))

pred$predvar[which.min(pred$allRRfit)]
thr <- 36.53
pred <- crosspred(basis.tm,         
                  model,         
                  at = seq(min(chic$rhum, na.rm = TRUE), max(chic$rhum, na.rm = TRUE), by = 0.5),         
                  cen = thr) 
plot(pred,  xlab = "Relative humidity (%)",  zlab = "Relative Risk",  ylab = "Lag (months)",  theta = 40,  
     phi = 25,   
     lphi = 30,   
     col = viridis(100))


plot(pred, "overall", xlab = "Relative humidity (%)", ylab = "RR",
     main = "")

plot(pred, "contour", cex.axis=1.2,cex.main=1.5,cex.lab=1.5,
     xlab="Relative humidity (%)", key.title=title("RR"),
     plot.title=title("",
                      xlab="Relative humidity (%)",ylab="Lag(months)"))

