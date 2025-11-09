
library(devtools)
library(ggradar)
library(ggplot2)
setwd("../data/")
dat=data.frame(  
  model=c("RF", "RSNNS", "KNN", "lightGBM", "SVR", 
          "Xgboost"),  
  RMSE=c("340.96", "483.74", "347.18", "398.43",
         "428.15", "339.94")
)
dat$RMSE <- as.numeric(dat$RMSE)
library(ggplot2)
jpeg(filename = "RSME.jpeg",width = 3000,
     height = 2800,units = "px",bg="white",res=600)
ggplot(dat, aes(x = reorder(model, -RMSE), y = RMSE, fill = model)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = RMSE), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("#FFCB5B","#A8D3A0","#FA8072","#9BD7F3",
                               "#7DC69B","#C9A1CA","#F2A1A7","#F8B072",
                               '#7092d2','#b6854d','#eb5b5e')) +
  labs(x = "", y = "RMSE", title = "") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 50, hjust = 1),
        legend.position = "none")
dev.off()


dat=data.frame(  
  model=c("RF", "RSNNS", "KNN", "lightGBM", "SVR", 
          "Xgboost"),  
  Rsquared=c("0.45", "0.56", "0.56","0.29", 
         "0.22", "0.50")
)
dat$Rsquared <- as.numeric(dat$Rsquared)
library(ggplot2)
jpeg(filename = "Rsquared.jpeg",width = 3000,
     height = 2800,units = "px",bg="white",res=600)
ggplot(dat, aes(x = reorder(model, -Rsquared), y = Rsquared, fill = model)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = Rsquared), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("#FFCB5B","#A8D3A0","#FA8072","#9BD7F3",
                               "#7DC69B","#C9A1CA","#F2A1A7","#F8B072",
                               '#7092d2','#b6854d','#eb5b5e')) +
  labs(x = "", y = "Rsquared", title = "") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")
dev.off()



dat=data.frame(  
  model=c("RF", "RSNNS", "KNN","lightGBM", "SVR", 
          "Xgboost"),  
  MAE=c("211.02", "249.67", "187.51", "260.52", 
             "192.93", "170.13")
)
dat$MAE <- as.numeric(dat$MAE)
library(ggplot2)
jpeg(filename = "MAE.jpeg",width = 3000,
     height = 2800,units = "px",bg="white",res=600)
ggplot(dat, aes(x = reorder(model, -MAE), y = MAE, fill = model)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = MAE), vjust = -0.5, size = 3) +
  scale_fill_manual(values = c("#FFCB5B","#A8D3A0","#FA8072","#9BD7F3",
                               "#7DC69B","#C9A1CA","#F2A1A7","#F8B072",
                               '#7092d2','#b6854d','#eb5b5e')) +
  labs(x = "", y = "MAE", title = "") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 51, hjust = 1),
        legend.position = "none")
dev.off()
