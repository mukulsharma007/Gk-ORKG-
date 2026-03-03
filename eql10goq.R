# /// script
# requires-r = "==4.5.0"
# dependencies = [
#   "ggplot2"==3.5.2",
#   "dplyr==1.1.4"
# ]
# ///

### Figure 6: PM2.5

library(ggplot2)
library(dplyr)

data <- read.csv("https://service.tib.eu/ldmservice/dataset/6044db3f-17da-4f9e-9752-93e53895c21e/resource/7fc35e90-d921-4433-b2c5-31568b849686/download/3esf2ud8.csv", sep = ";")
data$methods <- as.numeric(factor(data$methods))

data <- data[data$StringencyIndex >= 40 
             & data$methods <= 2 
             & !is.na(data$PM25_prcnt_change), 
             c("StringencyIndex", "PM25_prcnt_change")]

data$StringencyIndex <- cut(data$StringencyIndex, 
                            breaks=c(40, 60, 80, 100), 
                            labels=c("40-60","60-80","80-100"))

cor.boxplot.PM25 <- as.data.frame(summarise(
  group_by(data, StringencyIndex),
  ymin = quantile(PM25_prcnt_change, 0.10, na.rm = TRUE),
  lower = quantile(PM25_prcnt_change, 0.25, na.rm = TRUE),
  middle = quantile(PM25_prcnt_change, 0.50, na.rm = TRUE),
  upper = quantile(PM25_prcnt_change, 0.75, na.rm = TRUE),
  ymax = quantile(PM25_prcnt_change, 0.90, na.rm = TRUE),
  n = n()
))

ggplot(cor.boxplot.PM25, aes(x = StringencyIndex)) +
  geom_boxplot(
    aes(ymin = ymin, lower = lower, middle = middle, upper = upper, ymax = ymax),
    stat = "identity", 
    fill = "transparent", 
    color = "black", 
    size = 0.3
  ) +
  geom_point(
    aes(y = middle), 
    color = "black", 
    shape = 21, 
    size = 5, 
    stroke = 1, 
    fill = "blue"
  ) +
  geom_hline(
    yintercept = 0, 
    linetype = "dotted", 
    color = "black", 
    linewidth = 0.5
  ) +
  labs(
    title = expression(PM[2.5]), 
    x = "Stringency Index", 
    y = "percentage change"
  ) +
  scale_y_continuous(
    limits = c(-80, 80), 
    breaks = seq(-80, 80, by = 20)
  ) +
  theme_classic() +
  theme(
    plot.title = element_text(hjust = 0.5)
  ) +
  geom_text(
    aes(y = ymax + 5, label = paste(n)), 
    color = "gray60", 
    size = 3, 
    vjust = 0
  )