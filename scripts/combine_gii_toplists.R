library(tidyverse)

setwd("C:/Users/reb/OneDrive - Colostate/Thesis/InternationalProject/")

toplists <- read.csv("data/interim/toplists_all_clean.csv")
gii <- read.csv("data/interim/gii_clean_allyears.csv")
country_codes <- read.csv("data/interim/iso3_wa_country_codes.csv")

bigdata <- left_join(toplists, country_codes, 
                     by=c("Nat"),
                     relationship="many-to-many") %>% 
  left_join(.,gii, by=c("iso3","Year"))

write.csv(bigdata, "data/processed/toplists_gii_all.csv", row.names=F)

