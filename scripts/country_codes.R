library(tidyverse)
library(readxl)

setwd("C:/Users/reb/OneDrive - Colostate/Thesis/InternationalProject/")

rawcodes <- read.csv("country_codes.csv")
iso3 <- read_excel("iso2_iso3.xlsx") %>% select(-Country)

codes <- left_join(rawcodes, iso3, by=c("ISO.code"="Alpha-2 code")) %>% 
  select(Country, NOC, `Alpha-3 code`) %>% 
  rename(iso3 = `Alpha-3 code`)

write.csv(codes, "x_country_codes_iso3.csv", row.names = F)
