library(tidyverse)
library(stringr)
library(fixest)
library(huxtable)

setwd("C:/Users/reb/OneDrive - Colostate/Thesis/InternationalProject/")

toplists <- read.csv("toplists_all_clean.csv")
gii <- read.csv("gii_clean_allyears.csv")
country_codes <- read.csv("iso3_wa_country_codes.csv")

bigdata <- left_join(toplists, country_codes, 
                     by=c("Nat"),
                     relationship="many-to-many") %>% 
  left_join(.,gii, by=c("iso3","Year"))

data <- bigdata %>% 
  group_by(Year ,Gender, Event, Nat, gii, hdi, region) |> 
  summarize(Mark = min(Mark)) #%>% 

datares <- bigdata %>% 
  group_by(Year ,Gender, Event, Nat, gii, hdi, region) |> 
  summarize(ResultScore = max(ResultScore)) #%>% 

datadiff <- data %>% 
  pivot_wider(names_from=Gender, values_from=Mark) |> 
  mutate(diff=Women-Men,
         pctdiff = ((Women-Men)/Men) * 100)

datadiff %>% 
  ggplot(aes(x=gii, y=pctdiff))+
  geom_line(aes(y=0, color="red"), size=1)+
  geom_point(aes(x=gii, y=pctdiff), alpha=0.5)+ 
  facet_wrap(~Event, scales="fixed")+
  geom_smooth(aes(x=gii, y=pctdiff),method="lm")
  

datares %>% 
  filter(ResultScore > 0) %>% 
  ggplot(aes(x=gii, y=ResultScore, color=Gender))+
  scale_color_manual(values=c(
    Women="#F8766D", Men="#00BFC4"))+
  geom_point(alpha=0.5)+
  geom_smooth(method="lm")+
  facet_wrap(~Event)

data %>% 
  ggplot(aes(x=gii, y=Mark, color=Gender, shape=Gender))+
  scale_color_manual(values=c(
    Women="#F8766D", Men="#00BFC4"))+
  geom_point(alpha=0.35)+
  geom_smooth(method="lm")+
  facet_wrap(~Event, scales="free_y")

datadiff %>% 
  filter(!is.na(pctdiff), !is.na(gii)) %>%
  ungroup() %>% 
  count(Nat) %>% 
  #filter(n< 50) %>% 
  print(n=170)

p1 <- datadiff %>% 
  filter( !is.na(hdi)) %>%
  feols(pctdiff ~ gii| Nat)
p2 <- datadiff %>% 
  feols(pctdiff ~ gii + hdi | Nat)
p3 <- datadiff %>% 
  feols(pctdiff ~ gii + hdi + Event | Nat)
huxreg(p1, p2, p3)

n1 <- data %>% 
  filter(Event =="100m", !is.na(gii), !is.na(hdi)) %>% 
  feols(Mark ~ Gender| Nat)
l1 <- data %>% 
  filter(Event =="100m", !is.na(hdi)) %>% 
  feols(Mark ~ gii * Gender| Nat)
m1 <- data %>% 
  filter(Event =="100m") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
m2 <- data %>% 
  filter(Event =="800m") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
m3 <- data %>% 
  filter(Event =="1500m") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
m4 <- data %>% 
  filter(Event =="5000m") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
m5 <- data %>% 
  filter(Event =="10km") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
m6 <- data %>% 
  filter(Event =="Marathon") %>% 
  feols(Mark ~ gii * Gender + hdi| Nat)
huxreg("100m"=m1, "800m"=m2, "1500m"=m3, "5k"=m4, "10k"=m5, "Marathon"=m6)

huxreg(n1, l1, m1)

bigdata %>% select(Country, Nat, iso3) %>% 
  filter(is.na(iso3)) %>% 
  arrange(Nat) %>% 
  distinct() #%>% 
 # write.csv("io3_wa_country_codes.csv", row.names=F)

bigdata %>% filter(Nat=="ROT") %>% 
  select(Rank, Mark, Competitor, Nat, Year, Event, Gender)

gii %>% 
  select(iso3, country) %>% 
  distinct() %>% 
  arrange(country)

group_by(Gender, Event, Nat) |> 
  summarize(Mark = min(Mark))