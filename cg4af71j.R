# /// script
# requires-r = "==4.5.0"
# dependencies = [
#   "ggplot2"==3.5.2",
#   "dplyr==1.1.4"
# ]
# ///

### Figure 6: N02 accounted for meteorology

library(ggplot2)
library(dplyr)

### Step 1: data analysis

# data preparation & filtering

data <- read.csv("https://service.tib.eu/ldmservice/dataset/6044db3f-17da-4f9e-9752-93e53895c21e/resource/7fc35e90-d921-4433-b2c5-31568b849686/download/3esf2ud8.csv", sep = ";")
data$methods <- as.numeric(factor(data$methods))

data <- data[data$StringencyIndex >= 20 
             & data$methods <= 2 
             & !is.na(data$NO2_prcnt_change), 
             c("StringencyIndex", "NO2_prcnt_change")]

data$StringencyIndex <- cut(data$StringencyIndex, 
                            breaks=c(20, 40, 60, 80, 100), 
                            labels=c("20-40", "40-60","60-80","80-100"))

# computing percentiles for boxplots (10%, 25%, 50%, 75%, 90%)

cor.boxplot.NO2 <- as.data.frame(summarise(
  group_by(data, StringencyIndex),
  ymin = quantile(NO2_prcnt_change, 0.10, na.rm = TRUE),
  lower = quantile(NO2_prcnt_change, 0.25, na.rm = TRUE),
  middle = quantile(NO2_prcnt_change, 0.50, na.rm = TRUE),
  upper = quantile(NO2_prcnt_change, 0.75, na.rm = TRUE),
  ymax = quantile(NO2_prcnt_change, 0.90, na.rm = TRUE),
  n = n()
))

# generate boxplots (visualization of NO2 percentage change by stringency index)

ggplot(cor.boxplot.NO2, aes(x = StringencyIndex)) +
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
    fill = "#0000CC"
  ) +
  geom_hline(
    yintercept = 0, 
    linetype = "dotted", 
    color = "black", 
    linewidth = 0.5
  ) +
  labs(
    title = expression(NO[2]), 
    x = "Stringency Index", 
    y = "percentage change (account for meteorology)"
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