library(tidyverse)
library(janitor)
library(readxl) # for reading excel files
library(huxtable)

## load files 
setwd("C:\\Users\\reb\\OneDrive\ -\ Colostate\\Thesis\\InternationalProject\\")

#rawdata <- lapply(filenames, read_excel) # create array of the raw data files

m100m <- read_excel("2024M100m.xlsx")
w100m <- read_excel("2024W100m.xlsx")
m10km <- read_excel("2024M10k.xlsx")
w10km <- read_excel("2024W10k.xlsx")

gii <- read.csv("gii_clean.csv")
equalityindex <- read_excel("EqualityIndex.xlsx")
codes <- read.csv("gii_country_codes_key.csv")

## clean equality index

# Remove number rankings from country strings
strip_number <- Vectorize(function(Country) {
  return (strsplit(Country, "\\. ")[[1]][2])
})
equalityindex <- equalityindex |> 
  mutate(Country = strip_number(Country)) |> 
  # Replace — with NA
  mutate(`Public Opinion Index` = na_if(`Public Opinion Index`,"—")) |> 
  # rename columns to remove spaces
  rename(Public.Opinion.Index = `Public Opinion Index`,
         Equality.Index = `Equality Index`,
         Legal.Index = `Legal Index`) |> 
  # make public opinion index numeric instead of char
  mutate(Public.Opinion.Index = as.numeric(Public.Opinion.Index))


  


to_seconds <- function(str) {
  #s<- strsplit(str,":")[[1]]
  return ((as.numeric(strsplit(str,":")[[1]][1]) * 60) + as.numeric(strsplit(str,":")[[1]][2]))
}

to_seconds_v <- Vectorize(to_seconds)
to_seconds("26:34.93")

m100m <- m100m |> 
  mutate(Gender = "Men",
         Event = "100m")
w100m <- w100m |> 
  mutate(Gender = "Women",
         Event = "100m")
m10km <- m10km |> 
  mutate(Gender = "Men",
         Event = "10km")
w10km <- w10km |> 
  mutate(Gender = "Women",
         Event = "10km")


# TODO: This currently NAs hand times bc they end in "h"
m10km <- m10km |> 
  mutate(Mark = to_seconds_v(Mark))
w10km <- w10km |> 
  mutate(Mark = to_seconds_v(Mark))

events <- list(m100m, w100m, m10km, w10km)

rawdata<- bind_rows(events, .id = "df")

# cONVERT DATES from excel windows format
rawdata <- rawdata |> 
  mutate(Date = as.Date(as.numeric(Date),
                                origin = "1899-12-30"),
         DOB = as.Date(as.numeric(DOB),
                        origin = "1899-12-30"))


data<- rawdata |> 
  select(Gender, Event, Mark, Competitor, Nat)

best_times <- data |> 
  group_by(Gender, Event, Nat) |> 
  summarize(Mark = min(Mark)) |> 
  pivot_wider(names_from=Gender, values_from=Mark) |> 
  mutate(diff=Women-Men)


# join gii and times
gii_best_times <- best_times |> 
  full_join(codes, by=c("Nat"="Code")) |> 
  full_join(gii, by="Country") |> 
  select(-HDI.Rank, -GII.Rank) |> 
  mutate(Education.Gap = M.Education - F.Education,
         Labor.Participation.Gap = M.Labor.Participation - F.Labor.Participation)


anti_join(best_times, codes, by=c("Nat"="Code"))
anti_join(codes, gii, by="Country")
anti_join(gii, codes, by="Country")

# Join Equality index and times
gii_names <- c("Bolivia (Plurinational State of)",
  "Brunei Darussalam",
  "Cabo Verde",
  "Congo",
  "Congo (Democratic Republic of the)",
  "Czechia",
  "Eswatini (Kingdom of)",
  "Korea (Republic of)",
  "Iran (Islamic Republic of)",
  "Lao People's Democratic Republic",
  "Moldova (Republic of)",
  "Palestine, State of",
  "Russian Federation",
  "Syrian Arab Republic",
  "Tanzania (United Republic of)",
  "Türkiye",
  "Venezuela (Bolivarian Republic of)",
  "Viet Nam"
)
eqidx_names <- c("Bolivia",
  "Brunei",
  "Cape Verde",
  "Republic of the Congo",
  "Democratic Republic of the Congo",
  "Czech Republic",
  "Eswatini",
  "South Korea",
  "Iran",
  "Laos",
  "Moldova",
  "Palestine",
  "Russia",
  "Syria",
  "Tanzania",
  "Turkey",
  "Venezuela",
  "Vietnam"
)
country_mapping <- data.frame(
  gii_names, eqidx_names)

equidx_codes <- codes |>
  left_join(country_mapping, by=c("Country"="gii_names")) |> 
  mutate(Country = coalesce(eqidx_names, Country),
         Country = case_when(Country == "Côte d'Ivoire" ~ "Côte d’Ivoire",
                             TRUE ~ Country)) |> 
  select(-eqidx_names) |> 
  add_row(Code="KOS",Country="Kosovo") |> 
  add_row(Code="KIR",Country="Kiribati") |> 
  add_row(Code="SSD",Country="South Sudan")

equality_best_times <- best_times |> 
  left_join(equidx_codes, by=c("Nat"="Code")) |> 
  left_join(equalityindex, by="Country") |> 
  drop_na(diff, Equality.Index)

## Join all together
combined_best_times <- gii_best_times |> 
  full_join(equidx_codes, by=c("Nat"="Code")) |> 
  full_join(equalityindex, by=c("Country.y"="Country")) |> 
  #select(-Country.y) |> 
  rename(Country = Country.x) |> 
  distinct() |> 
  select(Nat, Country, Country.y, Event, GII, Equality.Index, everything())
  

# 100m
m1 <- gii_best_times %>% 
  filter(Event=="100m") %>%
  lm(diff ~ GII, data=.)

m2 <- gii_best_times %>% 
  filter(Event=="100m") %>%
  lm(diff ~ Maternal.Mortality.Ratio +
       Adolescent.Birth.Rate +
       Share.of.Seats.in.Parliament +
       F.Education +
       M.Education +
       F.Labor.Participation +
       M.Labor.Participation, data=.)
m5 <- gii_best_times %>% 
  filter(Event=="100m") %>%
  lm(diff ~ Maternal.Mortality.Ratio +
       Adolescent.Birth.Rate +
       Share.of.Seats.in.Parliament +
       Education.Gap +
       Labor.Participation.Gap, data=.)

huxreg(m1, m5)

# 10k
m3 <- gii_best_times %>% 
  filter(Event=="10km") %>%
  lm(diff ~ GII, data=.)

m4 <- gii_best_times %>% 
  filter(Event=="10km") %>%
  lm(diff ~ Maternal.Mortality.Ratio +
       Adolescent.Birth.Rate +
       Share.of.Seats.in.Parliament +
       F.Education +
       M.Education +
       F.Labor.Participation +
       M.Labor.Participation, data=.)

huxreg(m3, m4)

gii_best_times |> 
  filter(Event=="100m") %>%
  ggplot(aes(x=F.Labor.Participation, y=diff, label=Country))+
  geom_text(size=2.5, alpha=0.8) +
  stat_smooth( method="lm") +
  labs(title="Gender Equality and the Athletic Gender Gap",
       caption="Based on United Nations Development Programme Gender Inequality Index and WorldAthletics Top 100m times for 2024",
       x="Female Labor Participation Rate",
       y="Women's - Men's 100m time (sec)")

# Equality Index Analysis

e1 <- equality_best_times %>%
  filter(Event=="100m") %>%
  drop_na(Public.Opinion.Index) %>%
  lm(diff ~ Equality.Index, data=.)

e2 <- equality_best_times %>%
  filter(Event=="100m") %>%
  drop_na(Public.Opinion.Index) %>%
  lm(diff ~ Legal.Index + Public.Opinion.Index, data=.)

huxreg(e1, e2)

e3 <- equality_best_times %>%
  filter(Event=="10km") %>%
  drop_na(Public.Opinion.Index) %>%
  lm(diff ~ Equality.Index, data=.)

e4 <- equality_best_times %>%
  filter(Event=="10km") %>%
  drop_na(Public.Opinion.Index) %>%
  lm(diff ~ Legal.Index + Public.Opinion.Index, data=.)

huxreg(e3, e4)

## Analyze combined gii and equality index
c1 <- combined_best_times %>%
  filter(Event=="100m") %>%
  drop_na(Event, diff, GII ,Equality.Index) %>%
  lm(diff ~ GII + Equality.Index, data=.)

c2 <- combined_best_times %>%
  filter(Event=="100m") %>%
  select(-Country, -Country.y, -GII, -Equality.Index) %>%
  drop_na() %>%
  lm(diff ~ Maternal.Mortality.Ratio +
         Adolescent.Birth.Rate +
         Share.of.Seats.in.Parliament +
         F.Education +
         M.Education +
         F.Labor.Participation +
         M.Labor.Participation +
         Legal.Index +
         Public.Opinion.Index, data=.)

c3 <- combined_best_times %>%
  filter(Event=="10km") %>%
  select(-Country, -Country.y, -GII, -Equality.Index) %>%
  drop_na() %>%
  lm(diff ~ Maternal.Mortality.Ratio +
       Adolescent.Birth.Rate +
       Share.of.Seats.in.Parliament +
       F.Education +
       M.Education +
       F.Labor.Participation +
       M.Labor.Participation +
       Legal.Index +
       Public.Opinion.Index, data=.)

huxreg(c2, c3)  

