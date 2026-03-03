# /// script
# requires-r = "==4.5.0"
# dependencies = [
#   "ggplot2"==3.5.2",
#   "dplyr==1.1.4"
# ]
# ///

### Figure 5: NMVOCs

library(ggplot2)
library(dplyr)

# load data
data <- read.csv("https://service.tib.eu/ldmservice/dataset/6044db3f-17da-4f9e-9752-93e53895c21e/resource/7fc35e90-d921-4433-b2c5-31568b849686/download/3esf2ud8.csv", sep = ";")

# set region order for plot
region_levels <- c(
  "East Asia","South Asia","Southeast Asia","West Asia",
  "Central Asia","Europe","North America","South America",
  "Africa","Oceania"
)

# filter dataset for NMVOCs
temp <- data %>%
  filter(!is.na(GeographicalRegion) & GeographicalRegion!="Global") %>%
  filter(!is.na(NMVOCS_prcnt_change)) %>%
  mutate(GeographicalRegion=factor(GeographicalRegion, levels=region_levels))

temp <- temp[c("StudyStartDate", "StudyEndDate", "FirstAuthor", "DOI", "AdditionalDetails", "City", "Country", "GeographicalRegion", "methods", "platform", "StringencyIndex", "NMVOCS_prcnt_change", "NMVOCS_prcnt_change_er")]

# count studies and measurements by region
region_counts <- temp %>%
  group_by(GeographicalRegion) %>%
  summarise(
    n_measurements=n(),
    n_studies=n_distinct(DOI),
    .groups="drop"
  ) %>%
  mutate(label=paste0(GeographicalRegion," (",n_studies,"/",n_measurements,")"))

# construct label vector
all_labels <- sapply(region_levels, function(r){
  lab=region_counts$label[region_counts$GeographicalRegion==r]
  if(length(lab)==0) paste0(r," (0/0)") else lab
})

# join data and labels
input_NMVOCS <- temp %>%
  left_join(region_counts %>% select(GeographicalRegion,label), by="GeographicalRegion") %>%
  mutate(GeographicalRegion_label=factor(label, levels=all_labels))

# generate median values for NMVOCs
median_NMVOCS <- input_NMVOCS %>%
  group_by(GeographicalRegion_label) %>%
  summarise(median_val=median(NMVOCS_prcnt_change, na.rm=TRUE), .groups="drop")

# generate violin plots
ggplot(input_NMVOCS, aes(x=NMVOCS_prcnt_change, y=GeographicalRegion_label)) +
  geom_vline(xintercept=seq(-100,500,20), color="gray80", linewidth=0.3) +
  geom_violin(fill="lightblue", color=NA, alpha=0.3, scale="width", trim=TRUE) +
  geom_point(color="gray30", alpha=0.6, size=1.5,
             position=position_jitter(height=0.1, width=0)) +
  geom_point(data=median_NMVOCS,
             aes(x=median_val,y=GeographicalRegion_label),
             shape=21, fill="#0000CC", color="black", size=5, stroke=0.5) +
  geom_vline(xintercept=0, linetype="dashed", color="black", linewidth=0.4) +
  scale_x_continuous(limits=c(-100,100), breaks=seq(-100,100,20)) +
  scale_y_discrete(drop=FALSE) +
  labs(x="Observed change (%)", y=NULL, title=expression(NMVOC[s])) +
  theme_classic(base_size=12) +
  theme(plot.title=element_text(hjust=1, face="bold"))