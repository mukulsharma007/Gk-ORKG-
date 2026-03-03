# R version: 4.5.0
# Requirements: ggplot2 == 3.5.2 dplyr == 1.1.4 

### Manuscript: The global impacts of COVID-19 lockdowns on urban air pollution: A critical review and recommendations
### Authors: Georgios Gkatzelis et al. 2021. Elementa
### https://doi.org/10.1525/elementa.2021.00176

### Figure 5: NMVOCs

library(ggplot2)
library(dplyr)
source("utils/functions.r")

# load data
data <- read.csv(get_mapped_name("covid-aqs-database_2021-03-24_version_1.csv"), sep=";")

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
p <- ggplot(input_NMVOCS, aes(x=NMVOCS_prcnt_change, y=GeographicalRegion_label)) +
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

# save PNG
ggsave(get_mapped_name("figure5-NMVOCS.png"), plot = p)

# load DTR schemata (dt1: data analysis & dt2: descriptive statistics)

dt1 <- dtreg::load_datatype("https://doi.org/21.T11969/feeb33ad3e4440682a4d")
dt2 <- dtreg::load_datatype("https://doi.org/21.T11969/5b66cb584b974b186f37")

instance=dt1$data_analysis(
  is_implemented_by=get_resource_url("statement-015-snippet.R"),
  label="Median values of change of pollutants across datasets by region (NMVOCs).",
  has_part=dt2$descriptive_statistics(
  executes=dt2$software_method(
    label="summarise",
    has_support_url="https://www.rdocumentation.org/packages/dplyr/versions/0.7.8/topics/summarise",
    is_implemented_by='temp_analysis %>% group_by(GeographicalRegion) %>% summarise(median_val=median(NMVOCS_prcnt_change, na.rm=TRUE), .groups="drop")',
    part_of=dt2$software_library(
      label="dplyr",
      has_support_url="https://cran.r-project.org/web/packages/dplyr/index.html",
      version_info="1.1.4",
      part_of=dt2$software(
        label="R",
        version_info="4.5.0",
        has_support_url="https://www.r-project.org"
      )
    )
  ),
    has_input=dt2$data_item(
      label="Data set with studies across different countries documenting change of NMVOCs concentration.",
      source_table=input_NMVOCS,
      has_part=list(
        dt2$component(label="Country"),
        dt2$component(label="NMVOCs_prcnt_change")
      ),
      has_characteristic=dt2$matrix_size(
        number_of_rows=nrow(input_NMVOCS),
        number_of_columns=ncol(input_NMVOCS)
      )
    ),
    has_output=dt2$data_item(
      source_table=median_NMVOCS,
      has_part=list(
        dt2$component(label="GeographicalRegion"),
        dt2$component(label="median_val"),
        dt2$component(label="label"),
        dt2$component(label="GeographicalRegion_label"),
        dt2$component(label="upper"),
        dt2$component(label="ymax"),
        dt2$component(label="n")
      ),
      has_characteristic=dt2$matrix_size(
        number_of_rows=nrow(median_NMVOCS),
        number_of_columns=ncol(median_NMVOCS)
      ),
      has_expression=dt2$figure(
        source_url=get_resource_url("figure5-NMVOCS.png")
      )
    )
  )
)

# Write JSON-LD

json <- dtreg::to_jsonld(instance)
write(json, get_mapped_name("figure5-NMVOCS.json"))