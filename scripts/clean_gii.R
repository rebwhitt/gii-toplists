library(tidyverse)

setwd("C:/Users/reb/OneDrive - Colostate/Thesis/InternationalProject/")

rawgii <- read.csv("data/external/HDR25_Composite_indices_complete_time_series.csv")

gii <- rawgii %>% 
  select(iso3, country, region, matches("^[a-z]+_[12]")) %>% 
  pivot_longer(cols=matches("^[a-z]+_[12]"), 
               names_sep="_", 
               names_to=c("Measure","Year"),
               values_to="Value") %>% 
  pivot_wider(names_from=Measure,
              values_from=Value)
  
write.csv(gii, "data/interim/gii_clean_allyears.csv", row.names=F)
