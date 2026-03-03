# R version: 4.5.0
# Requirements: ggplot2 == 3.5.2 dplyr == 1.1.4 

### Manuscript: The global impacts of COVID-19 lockdowns on urban air pollution: A critical review and recommendations
### Authors: Georgios Gkatzelis et al. 2021. Elementa
### https://doi.org/10.1525/elementa.2021.00176

### Figure 6: O3 (not accounted for meteorology)

library(ggplot2)
library(dplyr)
source("utils/functions.r")

### Step 1: data analysis

# data preparation & filtering

data <- read.csv(get_mapped_name("covid-aqs-database_2021-03-24_version_1.csv"), sep = ";")
data$methods <- as.numeric(factor(data$methods))

data <- data[data$StringencyIndex >= 40 
             & data$methods >= 3
             & !is.na(data$O3_prcnt_change), 
             c("StringencyIndex", "O3_prcnt_change")]

data$StringencyIndex <- cut(data$StringencyIndex, 
                            breaks=c(40, 60, 80, 100), 
                            labels=c("40-60","60-80","80-100"))

# computing percentiles for boxplots (10%, 25%, 50%, 75%, 90%)

cor.boxplot.O3 <- as.data.frame(summarise(
  group_by(data, StringencyIndex),
  ymin = quantile(O3_prcnt_change, 0.10, na.rm = TRUE),
  lower = quantile(O3_prcnt_change, 0.25, na.rm = TRUE),
  middle = quantile(O3_prcnt_change, 0.50, na.rm = TRUE),
  upper = quantile(O3_prcnt_change, 0.75, na.rm = TRUE),
  ymax = quantile(O3_prcnt_change, 0.90, na.rm = TRUE),
  n = n()
))

# generate boxplots (visualization of O3 percentage change by stringency index)

figure6_O3 <- ggplot(cor.boxplot.O3, aes(x = StringencyIndex)) +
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

# save output data & graph

ggsave(get_mapped_name("figure6-O3.png"), plot = figure6_O3)
# write.table(cor.boxplot.O3, "cor.boxplot.O3.csv", sep = ";", dec = ".", row.names = FALSE, col.names = TRUE)

### Step 2: generate machine-readable description

# load DTR schemata (dt1: data analysis & dt2: descriptive statistics)

dt1 <- dtreg::load_datatype("https://doi.org/21.T11969/feeb33ad3e4440682a4d")
dt2 <- dtreg::load_datatype("https://doi.org/21.T11969/5b66cb584b974b186f37")

# create instance

instance <- dt1$data_analysis(
  is_implemented_by=get_resource_url("statement-006-snippet.R"),
  has_part=dt2$descriptive_statistics(
    label="Boxplots illustrating the change in O3 during lockdown across different levels of the stringency index (not accounted for meteorology).",
    executes=dt2$software_method(
      label="quantile",
      has_support_url="https://search.r-project.org/R/refmans/stats/html/quantile.html",
      is_implemented_by="quantile(data$O3_prcnt_change, probs = c(0.1, 0.25, 0.5, 0.75, 0.9))",
      part_of=dt2$software_library(
        label="stats",
        has_support_url="https://search.r-project.org/R/refmans/stats/html/00Index.html",
        version_info="4.4.2",
        part_of=dt2$software(
          label="R",
          version_info="4.4.2",
          has_support_url="https://www.r-project.org"
        ) 
      )
    ),
    has_input=dt2$data_item(
      label="Data set with stringency index and O3 change during lockdown.",
      source_table=get_resource_url("covid-aqs-database_2021-03-24_version_1.csv"),
      has_part=list(
        dt2$component(label="StringengyIndex"),
        dt2$component(label="O3_prcnt_change")
      ),
      has_characteristic=dt2$matrix_size(
        number_of_rows=nrow(data),
        number_of_columns=ncol(data)
      )
    ),
    has_output=dt2$data_item(
      source_table=cor.boxplot.O3,
      has_part=list(
        dt2$component(label="StringencyIndex"),
        dt2$component(label="ymin"),
        dt2$component(label="lower"),
        dt2$component(label="middle"),
        dt2$component(label="upper"),
        dt2$component(label="ymax"),
        dt2$component(label="n")
      ),
      has_characteristic=dt2$matrix_size(
        number_of_rows=nrow(cor.boxplot.O3),
        number_of_columns=ncol(cor.boxplot.O3)
      ),
      has_expression=dt2$figure(source_url=get_resource_url("figure6-O3.png"))
    )
  )
)

# convert to JSON-LD

json <- dtreg::to_jsonld(instance)
write(json, get_mapped_name("figure6-O3.json"))