library(dplyr)
library(ggplot2)
library(openxlsx)
library(data.table)
library(readxl)
rm(list = ls())
gc()
setwd("../data/")
df <- read_excel("Thailand_Summary.xlsx", sheet = 1)
head(df)
# cor.test(df$Value, df$G, use = "complete.obs")
# cor.test(df$Value, df$A, method = "spearman", use = "complete.obs")#
# cor.test(df$Value, df$A,method = "kendall", use = "complete.obs")
for(col in names(df)) {
  if(is.numeric(df[[col]])) {
    test_result <- shapiro.test(df[[col]])
    cat(sprintf("列名: %-15s p值: %.4f", col, test_result$p.value))
    if(test_result$p.value > 0.05) {
      cat(" (符合正态分布)\n")
    } else {
      cat(" (不符合正态分布)\n")
    }
  } else {
    cat(sprintf("列名: %-15s 不是数值型数据\n", col))
  }
}

test_result <- cor.test(df$G, df$JE_Cases,  #method = "spearman",
                        use = "complete.obs")
cor_value <- round(test_result$estimate, 3)
p_value <- signif(test_result$p.value, 3)
label_text <- paste0("r = ", cor_value, "\np-value = ", p_value)
label_text
label_text <- paste0("ρ = ", cor_value, "\np-value = ", p_value)
label_text
label_text <- paste0("ρ = ", cor_value, "\np-value < 0.001 ", "")
label_text

plot <- ggplot(df, aes(x = G, y = JE_Cases)) +
  geom_point(color = "#2C3E50", size = 3, alpha = 0.7) +  
  geom_smooth(method = "lm", se = TRUE, color = "#2980B9", 
              fill = "#AED6F1", alpha = 0.3, fullrange = FALSE) +
  scale_y_continuous(
    limits = c(0, NA), 
    #expand = expansion(mult = c(0.1, 0.1))  
  ) +
  # scale_x_continuous(expand = expansion(mult = 0.1)) +
  coord_cartesian(ylim = c(0, NA)) +  
  theme_minimal(base_size = 15) +
  theme(
    panel.grid = element_blank(),
    plot.background = element_rect(fill = "#F8F9F9", color = NA),
    panel.background = element_rect(fill = "#F8F9F9", color = NA),
    axis.line = element_line(color = "black", linewidth = 0.5),
    axis.ticks = element_line(color = "black")
  ) +
  labs(
    x = "Urban population using safely \nmanaged sanitation services (%)",
    y = "Cases of JE in Thailand",
    title = "Thailand"
  ) +
  annotate(
    "label",
    x = Inf, y = Inf,
    label = label_text,
    hjust = 1, vjust = 1.5,
    size = 5,
    fill = "white",
    color = "#C0392B",
    fontface = "bold"
  )
plot

jpeg(filename = "Thailand_JE_Cases_vs_Urban_Population using safely managed sanitation services.jpeg",width = 5600,
     height = 4800,units = "px",bg="white",res=1200)
print(plot)
dev.off()
