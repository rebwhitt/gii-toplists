library(tidyverse)
library(janitor)
library(forcats)
library(readxl) # for reading excel files
library(huxtable)

setwd("C:\\Users\\reb\\OneDrive\ -\ Colostate\\Thesis\\InternationalProject\\")
df <- read_excel("International\ Top\ Times.xlsx")

# United Nations Development Programme Gender Inequality Index (GII)
# https://hdr.undp.org/data-center/thematic-composite-indices/gender-inequality-index#/indicies/GII
gii_raw <- read_excel("HDR23-24_Statistical_Annex_GII_Table.xlsx")

# https://github.com/johnashu/datacamp/blob/master/medals/Summer%20Olympic%20medalists%201896%20to%202008%20-%20IOC%20COUNTRY%20CODES.csv
codes <- read.csv("country_codes.csv")

## Cleaning

gii <- gii_raw |> 
  drop_na(...1) |> 
  rename(HDI.Rank=...1,
         Country=`Table 5. Gender Inequality Index`,
         GII=...3,
         GII.Rank = ...5,
         Maternal.Mortality.Ratio = ...7,
         Adolescent.Birth.Rate = ...9,
         Share.of.Seats.in.Parliament = ...11,
         F.Education = ...13,
         M.Education = ...15,
         F.Labor.Participation = ...17,
         M.Labor.Participation = ...19
         ) |> 
  select(-...12, -...14, -...16) |> 
  drop_na(GII) |> 
  remove_empty("cols") |> 
  mutate(GII = na_if(GII,".."),
         GII.Rank = na_if(GII.Rank,".."),
         Maternal.Mortality.Ratio = na_if(Maternal.Mortality.Ratio,".."),
         Adolescent.Birth.Rate = na_if(Adolescent.Birth.Rate,".."),
         Share.of.Seats.in.Parliament = na_if(Share.of.Seats.in.Parliament,".."),
         F.Education = na_if(F.Education,".."),
         M.Education = na_if(M.Education,".."),
         F.Labor.Participation = na_if(F.Labor.Participation,".."),
         M.Labor.Participation = na_if(M.Labor.Participation ,"..")) |> 
  mutate(GII= as.numeric(GII))

write.csv(gii, "gii_clean.csv", row.names = FALSE)

codes <- codes |> 
  select(Country, NOC) |> 
  rename(Code = NOC)

## Wrangling

# get just times, country, gender from dataset and wrangle
times <- df |> 
  select(Gender, Mark, Nat) |> 
  pivot_wider(names_from=Gender, values_from=Mark) |> 
  mutate(diff=Women-Men)

# find non-matching country names
codes_names <- codes |> 
  filter(!(Country %in% gii$Country)) |> 
  select(Country)
gii_names <- gii |> 
  filter(!(Country %in% codes$Country)) |> 
  select(Country)

country_mapping <- data.frame(
  gii_names,
  codes_names =c("Hong Kong*", "Korea, South", "Czech Republic", "Turkey", NA,
    "Brunei", "Russia", "Iran", "Macedonia", "Moldova", NA, "Vietnam",
    "Palestine, Occupied Territories", "Venezuela", "Bolivia", "Cape Verde",
    NA, "Micronesia", NA, "Laos", "Swaziland", "Burma", "East Timor (Timor-Leste)",
    "Syria", "Cote d'Ivoire", "Tanzania", "Congo, Dem Rep", NA)
)

gii_country_codes_key <- codes |> 
  rename(codes_names=Country) |> 
  left_join(country_mapping, by="codes_names") |> 
  mutate(Country = coalesce(Country, codes_names)) |> 
  mutate(Code = ifelse(Code=="ROM", "ROU", Code), # Romania
         Code = ifelse(Code=="SCG", "SRB", Code), # Serbia 
         Code = ifelse(Code=="SIN", "SGP", Code),   # Singapore
         Code = ifelse(Code=="TRI", "TTO", Code)) |> # Trinidad and Tobago
  add_row(Code="MNE",Country="Montenegro") |> 
  add_row(Code="MNT",Country="Montserrat") |>
  add_row(Code="MHL",Country="Marshall Islands") |>
  select(Code, Country)

write.csv(gii_country_codes_key, "gii_country_codes_key.csv", row.names = FALSE)

## join all together
times_gii <- gii |>
  left_join(country_mapping, by.x="Country", by.y="codes_names") |> 
  mutate(Country = coalesce(codes_names, Country)) |> 
  select(Country, GII) |>
  full_join(codes, by="Country") |>  
  full_join(times, join_by(Code==Nat)) |> 
  drop_na(GII, Men, Women) 

# 129 full records
times_gii |> 
  drop_na(GII, Men, Women) |> 
  count()

## Analysis

# plot men's time by women's times scatter plot
times |> 
  ggplot(aes(x=Men, y=Women, label=Nat))+
  geom_text(size=2)+
  labs(title="Best 100M Times 2024")

# plot gender gap by country
times |> 
  drop_na(diff) |> 
  ggplot(aes(x=fct_reorder(factor(Nat), diff, mean), y=diff))+
  stat_summary()+
  theme(axis.text=element_text(size=5, angle=90))+
  labs(title="Gender gap in 100m performance, 2024",
       y="Women-Men (seconds)",
       x="Country")

times_gii |> 
  ggplot(aes(x=GII, y=diff, label=Country))+
  geom_text(size=2.5, alpha=0.8) +
  stat_smooth( method="lm") +
  labs(title="Gender Equality and the Athletic Gender Gap",
       caption="Based on United Nations Development Programme Gender Inequality Index and WorldAthletics Top 100m times for 2024",
       x="Gender Inequality Index",
       y="Women's - Men's 100m time (sec)")

# linear model
m1 <- lm(diff ~ GII, data=times_gii)
  summary(m1)
  
huxreg(m1)

